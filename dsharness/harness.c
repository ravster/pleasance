#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stdbool.h>
#include <dirent.h>
#include <curl/curl.h>
#include <cjson/cJSON.h>

#define API_URL "https://api.deepseek.com/chat/completions"
#define MODEL_NAME "deepseek-chat"

typedef struct {
	char *buf;
	size_t len;
} HttpBuffer;

// Called by curl to capture the http response.
size_t
write_cb(void *ptr, size_t size, size_t nmemb, void *userdata) {
	size_t total = size * nmemb;
	HttpBuffer *buf = (HttpBuffer *)userdata;
	char *tmp = realloc(buf->buf, buf->len + total + 1);
	if (!tmp) return 0;
	buf->buf = tmp;
	memcpy(buf->buf + buf->len, ptr, total);
	buf->len += total;
	buf->buf[buf->len] = 0;
	return total;
}

/* --- Security: Prevent Directory Traversal --- */
bool
is_safe_path(const char *path) {
	if (!path || path[0] == '/' || path[0] == '\\') return false;
	if (strstr(path, "..") != NULL) return false;
	return true;
}

/* --- Tool 1: list_files --- */
char*
tool_list_files(const char *sub_path) {
	if (!is_safe_path(sub_path)) return strdup("Error: Unsafe path.");
	DIR *dir = opendir(sub_path);
	if (!dir) return strdup("Error: Cannot open directory.");

	size_t cap = 4096, len = 0;
	char *out = malloc(cap);
	out[0] = 0;

	struct dirent *entry;
	while ((entry = readdir(dir)) != NULL) {
		if (strcmp(entry->d_name, ".") == 0 || strcmp(entry->d_name, "..") == 0) continue;
		size_t need = strlen(entry->d_name) + 4;
		if (len + need >= cap) {
			cap *= 2;
			out = realloc(out, cap);
		}
		len += snprintf(out + len, cap - len, "%s%s\n",
				entry->d_name, entry->d_type == DT_DIR ? "/" : "");
	}
	closedir(dir);
	return len > 0 ? out : strdup("(empty directory)");
}

/* --- Tool 2: read_file (Line-Range & Numbered) --- */
char*
tool_read_file(const char *path, int start_line, int end_line) {
	if (!is_safe_path(path)) return strdup("Error: Unsafe path.");
	FILE *fp = fopen(path, "r");
	if (!fp) return strdup("Error: File not found.");

	size_t cap = 8192, len = 0;
	char *out = malloc(cap);
	out[0] = 0;

	char line[4096];
	int cur = 0;
	while (fgets(line, sizeof(line), fp)) {
		cur++;
		if (cur < start_line) continue;
		if (cur > end_line) break;
		size_t need = strlen(line) + 32;
		if (len + need >= cap) {
			cap *= 2;
			out = realloc(out, cap);
		}
		len += snprintf(out + len, cap - len, "%d: %s", cur, line);
	}
	fclose(fp);
	return len > 0 ? out : strdup("(no lines in range)");
}

/* --- Tool 3: edit_file (Unique Search & Replace) --- */
static char *
tool_edit_file(const char *path, const char *search, const char *replace) {
	if (!is_safe_path(path)) return strdup("Error: Unsafe path.");
	if (!search || strlen(search) == 0) return strdup("Error: search_block cannot be empty.");

	FILE *fp = fopen(path, "rb");
	if (!fp) return strdup("Error: File not found.");
	fseek(fp, 0, SEEK_END);
	long fsize = ftell(fp);
	rewind(fp);

	char *content = malloc(fsize + 1);
	fread(content, 1, fsize, fp);
	content[fsize] = 0;
	fclose(fp);

	char *first = strstr(content, search);
	if (!first) {
		free(content);
		return strdup("Error: search_block not found verbatim. Re-read file to check exact spacing.");
	}
	size_t search_len = strlen(search);
	if (strstr(first + search_len, search) != NULL) {
		free(content);
		return strdup("Error: search_block matched multiple times. Provide more surrounding lines.");
	}

	// prefix is whatever is in the file till the portion that we want to change.
	size_t prefix_len = (size_t)(first - content);
	size_t replace_len = strlen(replace);
	size_t suffix_len = (size_t)fsize - prefix_len - search_len;

	char *updated = malloc(prefix_len + replace_len + suffix_len + 1);
	memcpy(updated, content, prefix_len);
	memcpy(updated + prefix_len, replace, replace_len);
	memcpy(updated + prefix_len + replace_len, first + search_len, suffix_len);
	updated[prefix_len + replace_len + suffix_len] = 0;

	// Dumb overwrite of the whole file. Nothing fancy here.
	fp = fopen(path, "wb");
	if (!fp) {
		free(content);
		free(updated);
		return strdup("Error: Failed to open file for writing.");
	}
	fwrite(updated, 1, prefix_len + replace_len + suffix_len, fp);
	fclose(fp);

	free(content);
	free(updated);
	return strdup("Success: File patched.");
}

/* --- Tool 4: compile (clang build of harness.c) --- */
static char *
tool_compile(void) {
	FILE *fp = popen("clang -Wall -Wextra harness.c -o harness -lcurl -lcjson 2>&1", "r");
	if (!fp) return strdup("Error: Failed to run clang.");

	size_t cap = 4096, len = 0;
	char *out = malloc(cap);
	out[0] = 0;

	char line[4096];
	while (fgets(line, sizeof(line), fp)) {
		size_t need = strlen(line) + 1;
		if (len + need >= cap) {
			cap *= 2;
			out = realloc(out, cap);
		}
		len += snprintf(out + len, cap - len, "%s", line);
	}

	int status = pclose(fp);
	if (status == -1) {
		out = realloc(out, len + 32);
		len += snprintf(out + len, 32, "\nError: pclose failed.\n");
		return out;
	}

	// pclose returns the wait status, so use WEXITSTATUS-style handling:
	// exit code lives in bits 8..15, raw signal status (if killed) in bits 0..6.
	int exit_code = (status >> 8) & 0xff;
	int term_sig = status & 0x7f;

	char summary[256];
	if (term_sig != 0) {
		snprintf(summary, sizeof(summary), "\n[compile] clang terminated by signal %d.\n", term_sig);
	} else if (exit_code == 0) {
		snprintf(summary, sizeof(summary), "\n[compile] Success: harness built (exit 0).\n");
	} else {
		snprintf(summary, sizeof(summary), "\n[compile] Failed: clang exited with status %d.\n", exit_code);
	}

	size_t slen = strlen(summary);
	out = realloc(out, len + slen + 1);
	memcpy(out + len, summary, slen + 1);
	return out;
}

/* --- Tool Dispatcher --- */
static char *
dispatch_tool(const char *name, const char *args_json) {
	cJSON *args = cJSON_Parse(args_json);
	if (!args) return strdup("Error: Invalid JSON arguments.");

	char *result = NULL;
	if (strcmp(name, "list_files") == 0) {
		cJSON *sub = cJSON_GetObjectItem(args, "sub_path");
		result = tool_list_files(cJSON_IsString(sub) ? sub->valuestring : ".");
	} else if (strcmp(name, "read_file") == 0) {
		cJSON *fp = cJSON_GetObjectItem(args, "file_path");
		cJSON *s = cJSON_GetObjectItem(args, "start_line");
		cJSON *e = cJSON_GetObjectItem(args, "end_line");
		result = tool_read_file(fp->valuestring, s->valueint, e->valueint);
	} else if (strcmp(name, "edit_file") == 0) {
		cJSON *fp = cJSON_GetObjectItem(args, "file_path");
		cJSON *sb = cJSON_GetObjectItem(args, "search_block");
		cJSON *rb = cJSON_GetObjectItem(args, "replace_block");
		result = tool_edit_file(fp->valuestring, sb->valuestring, rb->valuestring);
	} else if (strcmp(name, "compile") == 0) {
		result = tool_compile();
	} else {
		result = strdup("Error: Unknown tool.");
	}

	cJSON_Delete(args);
	return result;
}

// We don't bother closing fp or cleaning out cJSON because the whole process should fail
// if this doesn't work.
static cJSON*
load_tools_schema(const char* path) {
	FILE* fp = fopen(path, "rb");
	if (!fp) {
		fprintf(stderr, "Can't open tools.json.\n");
		return NULL;
	}
	if (fseek(fp, 0, SEEK_END) != 0) {
		fprintf(stderr, "Couldn't get to tools.json EOF.\n");
		return NULL;
	}
	long fsize = ftell(fp);
	if (fsize < 1) {
		fprintf(stderr, "tools.json is too small to make sense. size=%ld\n", fsize);
		return NULL;
	}
	rewind(fp);

	char* buf = malloc(fsize + 1);
	size_t read = fread(buf, 1, fsize, fp);
	buf[read] = 0;
	fclose(fp);

	cJSON* body = cJSON_Parse(buf);
	if (!body) {
		fprintf(stderr, "tools.json. Can't parse into json. buf=%s\n", buf);
		return NULL;
	}

	if (!cJSON_IsArray(body)) {
		fprintf(stderr, "tools.json must be an array. It is %s\n", buf);
		return NULL;
	}

	free(buf);
	return body;
}

// POST to DeepSeek
cJSON*
send_chat_request(CURL *curl, const char *api_key, cJSON *messages, cJSON *tools) {
	cJSON *payload = cJSON_CreateObject();
	cJSON_AddStringToObject(payload, "model", MODEL_NAME);
	cJSON_AddItemReferenceToObject(payload, "messages", messages);
	cJSON_AddItemReferenceToObject(payload, "tools", tools);

	char *body = cJSON_PrintUnformatted(payload);
	cJSON_Delete(payload);

	HttpBuffer resp = { .buf = malloc(1), .len = 0 };
	resp.buf[0] = '\0';

	char auth_header[256];
	snprintf(auth_header, sizeof(auth_header), "Authorization: Bearer %s", api_key);

	struct curl_slist *headers = NULL;
	headers = curl_slist_append(headers, "Content-Type: application/json");
	headers = curl_slist_append(headers, auth_header);

	curl_easy_setopt(curl, CURLOPT_URL, API_URL);
	curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers);
	curl_easy_setopt(curl, CURLOPT_POSTFIELDS, body);
	curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, write_cb);
	curl_easy_setopt(curl, CURLOPT_WRITEDATA, &resp);

	CURLcode res = curl_easy_perform(curl);
	curl_slist_free_all(headers);
	free(body);

	if (res != CURLE_OK) {
		fprintf(stderr, "CURL error: %s\n", curl_easy_strerror(res));
		free(resp.buf);
		return NULL;
	}

	// Simple marker to note in the UI that we are getting responses from DS.
	printf(".");
	cJSON *json_resp = cJSON_Parse(resp.buf);
	free(resp.buf);
	return json_resp;
}

int
main(void) {
	const char *api_key = getenv("DEEPSEEK_API_KEY");
	if (!api_key) {
		fprintf(stderr, "Error: DEEPSEEK_API_KEY not set.\n");
		return 1;
	}

	cJSON *tools = load_tools_schema("tools.json");
	if (!tools) {
		fprintf(stderr, "Error: Failed to load tools.json.\n");
		return 1;
	}

	curl_global_init(CURL_GLOBAL_DEFAULT);
	CURL *curl = curl_easy_init();

	/* Initialize Append-Only Message History */
	cJSON *messages = cJSON_CreateArray();
	cJSON *sys_msg = cJSON_CreateObject();
	cJSON_AddStringToObject(sys_msg, "role", "system");
	cJSON_AddStringToObject(sys_msg, "content",
			"You are a C coding assistant. Always inspect files with list_files and read_file "
			"before calling edit_file. Keep search_block verbatim without line numbers.");
	cJSON_AddItemToArray(messages, sys_msg);

	char input[4096];
	while (1) {
		printf("\nYou> ");
		if (!fgets(input, sizeof(input), stdin)) break;
		input[strcspn(input, "\n")] = '\0';
		if (strlen(input) == 0) continue;
		if (strcmp(input, "/exit") == 0) break;

		/* Append User Prompt */
		cJSON *user_msg = cJSON_CreateObject();
		cJSON_AddStringToObject(user_msg, "role", "user");
		cJSON_AddStringToObject(user_msg, "content", input);
		cJSON_AddItemToArray(messages, user_msg);

		/* Inner ReAct Tool Loop */
		while (1) {
			cJSON *resp = send_chat_request(curl, api_key, messages, tools);
			if (!resp) break;

			cJSON *choices = cJSON_GetObjectItem(resp, "choices");

			cJSON *first_choice = cJSON_GetArrayItem(choices, 0);
			if (!first_choice) {
				char *err = cJSON_Print(resp);
				fprintf(stderr, "API Error:\n%s\n", err);
				free(err);
				cJSON_Delete(resp);
				break;
			}
			cJSON assistant_msg = *cJSON_GetObjectItem(first_choice, "message");
			/* Duplicate and append assistant message verbatim to preserve prefix cache */
				cJSON_AddItemToArray(messages, cJSON_Duplicate(&assistant_msg, 1));
			cJSON *tool_calls = cJSON_GetObjectItem(&assistant_msg, "tool_calls");
			if (!cJSON_IsArray(tool_calls) || cJSON_GetArraySize(tool_calls) == 0) {
				cJSON *content = cJSON_GetObjectItem(&assistant_msg, "content");
				if (cJSON_IsString(content)) printf("\nDeepSeek>\n%s\n", content->valuestring);
				cJSON_Delete(resp);
				break;
			}
			/* Execute Every Requested Tool Call */
			cJSON *tc = NULL;
			cJSON_ArrayForEach(tc, tool_calls) {
				const char *tc_id = cJSON_GetObjectItem(tc, "id")->valuestring;
				cJSON *fn = cJSON_GetObjectItem(tc, "function");
				const char *fn_name = cJSON_GetObjectItem(fn, "name")->valuestring;
				const char *fn_args = cJSON_GetObjectItem(fn, "arguments")->valuestring;
				printf("[Tool: %s]\n", fn_name);
				char *tool_out = dispatch_tool(fn_name, fn_args);
				cJSON *tool_msg = cJSON_CreateObject();
				cJSON_AddStringToObject(tool_msg, "role", "tool");
				cJSON_AddStringToObject(tool_msg, "tool_call_id", tc_id);
				cJSON_AddStringToObject(tool_msg, "content", tool_out);
				cJSON_AddItemToArray(messages, tool_msg);
				free(tool_out);
			}
			cJSON_Delete(resp);
		}
	}

	cJSON_Delete(messages);
	cJSON_Delete(tools);
	curl_easy_cleanup(curl);
	curl_global_cleanup();
	return 0;
}
