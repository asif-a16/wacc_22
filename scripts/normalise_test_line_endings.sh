find test_golden -type f -exec sed -i 's/\r$//' {} \; # Change from CRLF to LF
git ls-files --eol