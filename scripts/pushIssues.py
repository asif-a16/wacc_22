import gitlab
import os
from datetime import datetime
import sys

def create_test_issue(file_path):
    """
    Creates a GitLab issue for a failing test file
    
    Args:
        file_path (str): Path to the failing test file
    """
    # Initialize GitLab connection (requires GITLAB_TOKEN environment variable)
    gl = gitlab.Gitlab('https://gitlab.doc.ic.ac.uk', private_token=os.getenv('GITLAB_TOKEN'))
    
    # Get the project
    project = gl.projects.get(156074)
    
    # Create issue title and description
    title = f"Fix failing test: {os.path.basename(file_path)}"
    description = f"""
    Test file requiring attention: `{file_path}`
    
    This test file is currently failing and needs investigation.
    When working on this, please delete the file from `pendingTests` in `src/test/wacc/integration/IntegrationTests.scala`.
    
    Created automatically on {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}
    """
    
    # Create the issue
    issue = project.issues.create({
        'title': title,
        'description': description,
        'labels': ['bug', 'test-failure']
    })
    
    return issue.iid  # Return the issue ID
# Read paths from stdin if piped, otherwise return empty list
def get_paths_from_stdin():
    if not sys.stdin.isatty():
        return [line.strip() for line in sys.stdin]
    return []

def main():
    paths = get_paths_from_stdin()
    for path in paths:
        issue_id = create_test_issue(path)
        print(f"Created issue #{issue_id} for {path}")

if __name__ == "__main__":
    main()
