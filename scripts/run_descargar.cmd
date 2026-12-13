@echo off
setlocal
set "DESCARGAR_AMBIENTE_OK=1"
set "RETICULATE_PYTHON=C:\Users\pedro\AppData\Local\Programs\Python\Python312\python.exe"
set "EARTHENGINE_PROJECT=mapbiomas-chile"
set "RSCRIPT=%LOCALAPPDATA%\Programs\R\R-4.6.2\bin\Rscript.exe"
cd /d "%~dp0\.."
echo Usando %RSCRIPT%
echo Carpeta %CD%
"%RSCRIPT%" --vanilla scripts\descargar_ambiente.R
exit /b %ERRORLEVEL%
