# SPDX-License-Identifier: GPL-3.0-or-later
# Run vkcost into OUT, with nvidia-smi sampling the clocks every 250 ms (when it exists).
# usage: run.ps1 -Bin build-vkcost\vkcost.exe -Out results\2026-12-05 [-Extra '--only vkCmdDraw']
param([string]$Bin = "$PSScriptRoot\vkcost.exe", [string]$Out = "results\$(Get-Date -Format yyyy-MM-dd)",
      [string]$Extra = '')
New-Item -ItemType Directory -Force $Out | Out-Null
$smi = $null
if (Get-Command nvidia-smi -ErrorAction SilentlyContinue) {
    $smi = Start-Process nvidia-smi -ArgumentList ('--query-gpu=timestamp,clocks.gr,clocks.sm,clocks.mem,pstate,' +
        'temperature.gpu,power.draw,utilization.gpu --format=csv -lms 250') `
        -RedirectStandardOutput "$Out\clocks.csv" -NoNewWindow -PassThru
}
try {
    $t0 = Get-Date
    # Start-Process, not &: Windows PowerShell 5.1 turns a native program's stderr into errors
    $p = Start-Process $Bin -ArgumentList "--out `"$Out`" $Extra" -NoNewWindow -Wait -PassThru `
        -RedirectStandardError "$Out\progress.txt" -RedirectStandardOutput "$Out\stdout.txt"
    "exit $($p.ExitCode), $([int]((Get-Date) - $t0).TotalSeconds) s" | Out-File -Encoding utf8 "$Out\run.txt"
} finally {
    if ($smi) { Stop-Process -Id $smi.Id -ErrorAction SilentlyContinue }
}
