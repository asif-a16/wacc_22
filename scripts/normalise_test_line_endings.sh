find test_golden test_integration -type f -exec sed -i 's/\r$//' {} \; # Change from CRLF to LF
git ls-files --eol