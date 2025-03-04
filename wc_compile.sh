#!/bin/bash

# Ensure the input file is provided
if [ -z "$1" ]; then
    echo "Usage: $0 <file.wacc>"
    exit 1
fi

# Remove the .wacc extension
fp="${1%.wacc}"
file_name=$(basename "$fp")

# Calculate the destination folder by finding the directory above "test_integration"
fullPath=$(realpath "$1")
dest=$(echo "$fullPath" | sed -E 's|(.*)/test_integration.*|\1|')

if [[ "$fullPath" == "$dest" ]]; then
    echo "Error: Input path does not contain 'test_integration' directory."
    exit 1
fi

# Print the file being processed
echo "Processing file: $fp.wacc"
echo "Destination: $dest"

# Run Scala commands
scala clean .
scala . -- "$fp.wacc" compile

# Rename and move the generated .s file
compiled_file="$dest/$file_name.s"
if [ -f "$compiled_file" ]; then
    mv -f "$compiled_file" "$dest/asm.s"
    echo "Renamed $compiled_file to $dest/asm.s"
else
    echo "Error: Expected compiled file '$compiled_file' not found."
    exit 1
fi
