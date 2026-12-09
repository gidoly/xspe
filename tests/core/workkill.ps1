param(
    [Parameter(Mandatory = $true)][string]$Ctil,
    [Parameter(ValueFromRemainingArguments = $true)][string[]]$Inputs
)
$ErrorActionPreference = "Stop"

$dir = Join-Path ([IO.Path]::GetTempPath()) ("ctil-workkill-" + $PID + "-" + [Guid]::NewGuid().ToString("N").Substring(0, 8))
$marks = Join-Path $dir "marks"
$marksLisp = Join-Path $dir "marks.lisp"
New-Item -ItemType Directory -Path $marks -Force | Out-Null
$marksEsc = ($marks -replace '\\', '/')
[IO.File]::WriteAllText($marksLisp, "(in-package :core) (defparameter *marks* `"$marksEsc`")`n")

try {
    $argsList = @("--eval")
    for ($i = 0; $i -lt $Inputs.Count; $i++) {
        if ($i -eq ($Inputs.Count - 1)) {
            $argsList += $marksLisp
        }
        $argsList += $Inputs[$i]
    }
    $errFile = Join-Path $dir "err.txt"
    $outFile = Join-Path $dir "out.txt"
    $proc = Start-Process -FilePath $Ctil -ArgumentList $argsList -PassThru -NoNewWindow `
        -RedirectStandardOutput $outFile -RedirectStandardError $errFile

    $started = $false
    for ($i = 0; $i -lt 600; $i++) {
        if ((Get-ChildItem $marks -ErrorAction SilentlyContinue | Measure-Object).Count -gt 0) {
            $started = $true
            break
        }
        if ($proc.HasExited) {
            $err = if (Test-Path $errFile) { Get-Content $errFile -Raw } else { "" }
            throw "workkill: no item began (exit $($proc.ExitCode)): $err"
        }
        Start-Sleep -Milliseconds 100
    }
    if (-not $started) {
        Stop-Process -Id $proc.Id -Force -ErrorAction SilentlyContinue
        throw "workkill: timed out waiting for worker mark"
    }
    if ($proc.HasExited) {
        throw "workkill: ctil ended before kill"
    }

    Stop-Process -Id $proc.Id -Force
    $proc.WaitForExit()
    Start-Sleep -Seconds 1

    $began = (Get-ChildItem $marks -ErrorAction SilentlyContinue | Measure-Object).Count
    $orphans = Get-CimInstance Win32_Process -Filter "Name='ctil.exe'" -ErrorAction SilentlyContinue |
        Where-Object { $_.CommandLine -and $_.CommandLine.Contains($marksEsc) }
    Write-Output "items begun: $began of 60; orphan workers: $(($orphans | Measure-Object).Count)"
    if ($orphans) {
        $orphans | ForEach-Object { Stop-Process -Id $_.ProcessId -Force -ErrorAction SilentlyContinue }
        throw "workkill: orphan worker process remained after parent kill"
    }
    if ($began -ge 60) {
        throw "workkill: workers went on to all $began items after ctil was killed"
    }
} finally {
    Remove-Item -Recurse -Force $dir -ErrorAction SilentlyContinue
}
