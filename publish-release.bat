@echo off

:: Set release
if "%~1"=="" (
    echo Usage: %~0 release
    exit /b 1
)
set release=%~1

:: Build all
call util\build-compressor.bat
call util\build-engine.bat
call util\build-server.bat
call util\build-utilities.bat
call util\build-editors.bat

:: Game and developer archives use binaries from Server-Windows.
for %%D in (
    Engine-Windows\bin\Debug
    Engine-Windows\bin\RelWithDebInfo
    Engine-Windows\bin\Release
    Server-Windows\bin\RelWithDebInfo
    Server-Windows\bin\Release
    Editors-Windows\bin\Debug
    Editors-Windows\bin\RelWithDebInfo
    Utilities-Windows\bin\Debug
    Utilities-Windows\bin\RelWithDebInfo
) do (
    if not exist "build\x64\%%D\alsoft.ini" (
        echo ERROR: Missing build\x64\%%D\alsoft.ini
        exit /b 1
    )
)

:: Prepare packing
call util\generate-patch.bat build\x64\Compressor-Windows\bin\Release\xrCompress.exe
call util\clear-utilities.bat

:: Pack all
call util\pack-assets.bat %release%
call util\pack-dependencies.bat %release%
call util\pack-packages.bat %release%
call util\pack-engine.bat %release%
call util\pack-server.bat %release%
call util\pack-utilities.bat %release%
call util\pack-editors.bat %release%
call util\pack-builds.bat %release%
