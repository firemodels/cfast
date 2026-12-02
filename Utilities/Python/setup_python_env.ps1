# Dot-source to configure and activate CFAST's Python environment on Windows:
# . .\setup_python_env.ps1 [--batchmode]
# Existing environments are reused; changed requirements are installed in place.
function Initialize-CfastPythonEnv {
    param([string[]]$Options)
    $ErrorActionPreference = 'Stop'
    foreach ($Option in $Options) {
        if ($Option -notin @('--batchmode', '-BatchMode')) { throw "Unknown argument: $Option" }
    }
    $Repo = [IO.Path]::GetFullPath((Join-Path $PSScriptRoot '../..'))
    $GitHubDir = Join-Path $Repo '.github'
    $FdsUtilities = [IO.Path]::GetFullPath((Join-Path $Repo '../fds/Utilities/Python'))
    $Requirements = Join-Path $GitHubDir 'requirements.txt'
    $Venv = Join-Path $GitHubDir 'cfast_python_env'
    $Interpreter = Join-Path $Venv 'Scripts/python.exe'
    if (-not (Test-Path -LiteralPath $Requirements -PathType Leaf)) { throw "Missing Python requirements: $Requirements" }
    if (-not (Test-Path -LiteralPath (Join-Path $FdsUtilities 'setup.py') -PathType Leaf)) { throw "Missing FDS Python utilities: $FdsUtilities" }
    if (-not (Test-Path -LiteralPath $Interpreter -PathType Leaf)) {
        & python -c 'import sys; sys.exit(not ((3, 9) <= sys.version_info[:2] < (3, 15)))'
        if ($LASTEXITCODE -ne 0) { throw 'Python 3.9 through 3.14 is required.' }
        & python -m venv $Venv
        if ($LASTEXITCODE -ne 0) { throw 'Failed to create CFAST Python environment.' }
    }
    $InstalledRequirements = Join-Path $Venv 'cfast_requirements.txt'
    if (-not (Test-Path -LiteralPath $InstalledRequirements) -or
        (Get-FileHash -LiteralPath $Requirements).Hash -ne (Get-FileHash -LiteralPath $InstalledRequirements).Hash) {
        & $Interpreter -m pip install --upgrade pip
        if ($LASTEXITCODE -ne 0) { throw 'Failed to upgrade pip.' }
        & $Interpreter -m pip install -r $Requirements -e $FdsUtilities
        if ($LASTEXITCODE -ne 0) { throw 'Failed to install CFAST Python requirements.' }
        Copy-Item -LiteralPath $Requirements -Destination $InstalledRequirements -ErrorAction Stop
    }
    . (Join-Path $Venv 'Scripts/Activate.ps1')
    $env:PYTHONPATH = (Join-Path $Repo '../fds/Utilities/Python') + [IO.Path]::PathSeparator + $env:PYTHONPATH
    & $Interpreter -c 'import fdsplotlib, numpy, pandas, scipy, matplotlib, PySide6'
    if ($LASTEXITCODE -ne 0) { throw 'CFAST Python dependency check failed.' }
    Write-Host "CFAST Python environment ready: $Venv"
}

Initialize-CfastPythonEnv -Options $args
