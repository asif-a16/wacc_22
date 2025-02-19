import os
import json
import yaml
import requests
from rich.progress import track

# Base URL and endpoint for the compile API
BASE_URL = "https://wacc-vm.doc.ic.ac.uk"
COMPILE_ENDPOINT = "/compile/plain"
URL = BASE_URL + COMPILE_ENDPOINT

# Headers to be used with the requests
HEADERS = {
    "accept": "application/json",
    "Content-Type": "application/json"
}

# Base directory for saving results
RESULTS_DIR = "results"

def read_test_files(yml_path: str):
    """
    Read the YAML file and return a flat list of test file names.
    """
    with open(yml_path, "r", encoding="utf-8") as f:
        data = yaml.safe_load(f)
    files = []
    for suite in data.get("suites", []):
        tests = suite.get("tests", [])
        files.extend(tests)
    return files

def save_result(original_file: str, ext: str, content: str):
    """
    Save content to a file whose path mirrors the original file's path.
    The file extension is replaced by the provided ext.
    For example, if original_file is 'valid/variables/boolDeclaration2.wacc'
    and ext is '.out', then the output is saved as 'results/valid/variables/boolDeclaration2.out'
    """
    dir_name, base_name = os.path.split(original_file)
    base, _ = os.path.splitext(base_name)
    new_filename = f"{base}{ext}"
    full_dir = os.path.join(RESULTS_DIR, dir_name)
    os.makedirs(full_dir, exist_ok=True)
    output_path = os.path.join(full_dir, new_filename)
    with open(output_path, "w", encoding="utf-8") as f:
        f.write(content)
    print(f"Saved: {output_path}")

def compile_file(filename: str):
    """
    Send a compile request for the given filename and outMode.
    Returns the JSON response.
    """
    payload = {
        "flags": {
            "Compile": {
                "opt": {
                    "peepholeSimple": False,
                    "peepholeMul": False,
                    "peepholeSubst": False,
                    "betterDivMod": False
                },
                "target": {
                    "Amd64": {
                        "intel": True
                    }
                },
                "outMode": {
                    "Asm": {}
                },
                "printAssembly": True,
                "verbose": False,
                "ansi": False
            }
        },
        "file": {
            "WaccExample": {
                "filename": filename
            }
        }
    }
    response = requests.post(URL, headers=HEADERS, data=json.dumps(payload))
    response.raise_for_status()
    return response.json()

def main():
    # Read the list of test file names from the YAML file
    test_files = read_test_files("tests.yml")
    total_files = len(test_files)
    print(f"Found {total_files} test files.")

    # Process each file with a progress bar
    for filename in track(test_files, description="Processing files..."):
        try:
            # Request assembly output
            compile_response = compile_file(filename)
            asm_code = compile_response.get("asm", "")
            save_result(filename, ".asm", asm_code)

        except requests.HTTPError as http_err:
            print(f"HTTP error for {filename}: {http_err}")
        except Exception as err:
            print(f"Error for {filename}: {err}")

if __name__ == "__main__":
    main()
