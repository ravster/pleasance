#!/bin/bash

# MUST have DEEPSEEK_API_KEY in the env first, or the harness wouldn't work.
# export DEEPSEEK_API_KEY=foo
# The same clang command is exposed as the "compile" tool in harness.c,
# so the model can rebuild after editing. Keep these two in sync.
clang \
  -Wall -Wextra \
  harness.c \
  -o harness \
  -lcurl -lcjson

# Optional: run "./harness" yourself, or pass "run" as the only arg.
if [ "$1" = "run" ]; then
  ./harness
fi
