@echo off
setlocal

:: Set compressor
if "%~1"=="" (
    echo Usage: %~0 compressor
    exit /b 1
)
set "compressor=%~1"

git clone https://github.com/ixray-team/ixray-multiplatform-assets ./temp || exit /b 1

set "result=1"
call :generate gamedata temp\gamedata_cop patch || goto cleanup
call :generate gamedata_cs temp\gamedata_cs patch_cs || goto cleanup
call :generate gamedata_soc temp\gamedata_soc patch_soc || goto cleanup
call :generate gamedata_coc temp\gamedata_coc patch_coc || goto cleanup
set "result=0"

:cleanup
rd /s /q temp
exit /b %result%

:generate
"%compressor%" -diff %1 %2 -out %3
if not "%errorlevel%"=="0" (
    echo ERROR: %compressor% failed for %1 with exit code %errorlevel% 1>&2
    exit /b 1
)
if not exist "%~3\" (
    echo ERROR: %compressor% did not create %3 1>&2
    exit /b 1
)
exit /b 0
