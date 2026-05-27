param(
    [int]$Port = 3842,
    [string]$Host = "127.0.0.1"
)

$scriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$appDir = Split-Path -Parent $scriptDir
Set-Location $appDir

Write-Host "Starting MIMIC Shiny app on http://${Host}:${Port} ..."
Rscript.exe (Join-Path $scriptDir "run_shiny.R") $Port $Host
