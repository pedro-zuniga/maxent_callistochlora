# Lanza la descarga de ambiente con el R instalado para este proyecto.
$ErrorActionPreference = "Stop"
$Rscript = Join-Path $env:LOCALAPPDATA "Programs\R\R-4.6.2\bin\Rscript.exe"
if (-not (Test-Path $Rscript)) {
  throw "No se encontro Rscript en $Rscript"
}
$root = Split-Path $PSScriptRoot -Parent
Set-Location $root
$env:DESCARGAR_AMBIENTE_OK = "1"
$env:Path = (Split-Path $Rscript -Parent) + ";" + $env:Path
Write-Host "Usando $Rscript"
Write-Host "Carpeta $root"
& $Rscript --vanilla "scripts\descargar_ambiente.R"
exit $LASTEXITCODE
