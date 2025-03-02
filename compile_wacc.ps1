# PowerShell script to compile a .wacc file and move the output
param(
    [string]$inputFile
)

# Ensure the input file is provided
if (-not $inputFile) {
    Write-Host "Usage: script.ps1 <file.wacc>"
    exit 1
}

# Remove the .wacc extension
$fp = [System.IO.Path]::ChangeExtension($inputFile, $null).TrimEnd('.')

# Calculate the destination folder by finding the directory above "test_integration"
$fullPath = [System.IO.Path]::GetFullPath($inputFile)
$pathParts = $fullPath -split "test_integration"

if ($pathParts.Length -lt 2) {
    Write-Host "Error: Input path does not contain 'test_integration' directory."
    exit 1
}

$dest = $pathParts[0].TrimEnd('\')

# Print the file being processed
Write-Host "Processing file: $fp.wacc"
Write-Host "Destination: $dest"

# Run Scala commands
scala clean .
scala . -- "$fp.wacc" compile

# Move the generated .s file to the destination
Move-Item "$fp.s" "$dest\asm.s" -Force