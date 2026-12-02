$ErrorActionPreference = "Stop"

$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
if ([string]::IsNullOrWhiteSpace($ScriptDir)) {
    $ScriptDir = "."
}

Set-Location $ScriptDir

$env:CFAST_SIGNING_CERT_SHA1 = "6E0E680BF8D66D576E5330D41C0EF4EC2828BE81"
$env:SIGNTOOL_EXE = "C:\Program Files (x86)\Windows Kits\10\bin\10.0.26100.0\x64\signtool.exe"

# Prefer the newest supported interpreter known to the py launcher, and fall
# back to python on PATH.
$Python = "python"
if (Get-Command py -ErrorAction SilentlyContinue) {
    foreach ($Version in "3.14", "3.13", "3.12", "3.11", "3.10", "3.9") {
        $Candidate = cmd /c "py -$Version -c ""import sys; print(sys.executable)"" 2>nul"
        if ($LASTEXITCODE -eq 0 -and $Candidate) {
            $Python = $Candidate
            break
        }
    }
}

$LogDir = Join-Path $ScriptDir "logs"
New-Item -ItemType Directory -Force -Path $LogDir | Out-Null
$Log = Join-Path $LogDir ("windows_bundle_{0}.log" -f (Get-Date -Format "yyyyMMdd_HHmmss"))

Write-Output "*** Python: $Python"
Write-Output "*** Log:    $Log"

# Merge stderr into stdout inside cmd so PowerShell does not report build
# output written to stderr as errors.
$PSDefaultParameterValues["Out-File:Encoding"] = "utf8"
cmd /c """$Python"" .\build_windows_bundle.py --manuals-from-release --upload 2>&1" | Tee-Object -FilePath $Log
$Status = $LASTEXITCODE

# Email the bundle result to the addresses in the mailToCFAST environment
# variable (separated by spaces, commas, or semicolons).  This is the Windows
# counterpart of mailToCFAST in ~/.bash_profile on macOS.  It is a per-user
# environment variable, stored in the registry under HKCU\Environment:
#
#   view:   [Environment]::GetEnvironmentVariable("mailToCFAST", "User")
#   set:    [Environment]::SetEnvironmentVariable("mailToCFAST", "a@nist.gov b@nist.gov", "User")
#   remove: [Environment]::SetEnvironmentVariable("mailToCFAST", $null, "User")
#   GUI:    Start menu > "Edit environment variables for your account"
#
# The registry value is read directly as a fallback so a change takes effect
# on the next run without logging out or restarting the Task Scheduler.
$MailTo = $env:mailToCFAST
if ([string]::IsNullOrWhiteSpace($MailTo)) {
    $MailTo = [Environment]::GetEnvironmentVariable("mailToCFAST", "User")
}
if (-not [string]::IsNullOrWhiteSpace($MailTo)) {
    try {
        $Result = "failure"
        if ($Status -eq 0) { $Result = "success" }
        $Message = New-Object System.Net.Mail.MailMessage
        $Message.From = "firebot@nist.gov"
        foreach ($Address in ($MailTo -split "[\s,;]+" | Where-Object { $_ })) {
            $Message.To.Add($Address)
        }
        $Message.Subject = "CFAST Windows bundle $Result on $env:COMPUTERNAME"
        $Message.Body = "Exit status: $Status`nLog: $Log`n"
        $Smtp = New-Object System.Net.Mail.SmtpClient("smtp.nist.gov", 25)
        $Smtp.EnableSsl = $true   # STARTTLS, as in run_macos_bundle.sh
        $Smtp.Timeout = 20000
        $Smtp.Send($Message)
        Write-Output "*** Bundle status email sent to: $MailTo"
    } catch {
        # Never let a mail problem change the bundle exit status.
        Write-Output "*** WARNING: bundle status email submission failed: $_"
        "$_" | Out-File -FilePath "$Log.mail_error.txt"
    }
}

exit $Status
