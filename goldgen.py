import yaml, subprocess, re

ansi_escape = re.compile(r'\x1B(?:[@-Z\\-_]|\[[0-?]*[ -/]*[@-~])')

def capture_command_output(command):
    result = subprocess.run(command, capture_output=True, text=True, shell=True)
    output = result.stdout.strip()
    return ansi_escape.sub('', output)

with open('src/test/resources/tests.yml') as f:
    tests = yaml.load(f, Loader=yaml.FullLoader)

    for scope in tests["scopes"]:
        if scope["expected"] != 0:
            for suite in scope["suites"]:
                for test in suite["tests"]:
                    res = capture_command_output(f"java -jar wacc-reference-cli.jar test_integration/{test}")
                    with open(f"test_golden/{test}.golden", "w") as t:
                        t.write(res)
                        print(f"Generated golden file for {test}") 