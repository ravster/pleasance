#!/bin/bash

# MUST have DEEPSEEK_API_KEY in the env first, or the harness wouldn't work.
# export DEEPSEEK_API_KEY=foo
clang \
  -Wall -Wextra \
  harness.c \
  -o harness \
  -lcurl -lcjson
./harness
