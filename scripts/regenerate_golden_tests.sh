scala-cli test . --test-only *SyntaxError* -- -D"golden.mode=generate"
scala-cli test . --test-only *SemanticError* -- -D"golden.mode=generate"
