@echo off
setlocal
powershell.exe -NoProfile -File "%~dp0build-levels.ps1" -SdkRoot "%~dp0." %*
set "result=%errorlevel%"
if not "%result%"=="0" echo Export failed. Check the batch log.
if "%~1"=="" pause
exit /b %result%
