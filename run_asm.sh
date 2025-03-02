#!/bin/bash

# Check if a file name argument is provided
if [ -z "$1" ]; then
  echo "Usage: $0 <file_name>"
  exit 1
fi

# File name provided as argument
FILE_NAME=$1

# Run the Scala clean command
scala clean . && gcc -o "$FILE_NAME" -z noexecstack "$FILE_NAME".s

# Display console output
printf "\e[1;36mConsole output:\n\e[0m"

# Run the program directly, which will show the segmentation fault correctly
# We use a subshell to capture the exit code
output=$(./"$FILE_NAME" 2>&1)
EXIT_CODE=$?

if [ $EXIT_CODE -eq 139 ]; then
    echo "Segmentation fault (core dumped)"
fi

# Print the output
echo "$output"

# Display completion message with exit code
printf "\n\n\e[1;32mCompleted with exit code \e[1;35m$EXIT_CODE\e[0m\n"