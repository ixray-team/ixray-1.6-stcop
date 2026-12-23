#requires -Version 7.0
# Run the real editors against a disposable Shadow of Chernobyl SDK workspace.
# Requires PowerShell 7 on Windows, an interactive desktop and a built editor configuration.
# Example: pwsh -File util/test-editors.ps1 -SdkRoot D:\Editors\soc\level_editor
# Use -Mode Smoke for startup checks or -Mode Stress -Iterations 10 to repeat regression tests.
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$SdkRoot,
    [string]$BinDir = "$PSScriptRoot/../build/bin/RelWithDebInfo",
    [ValidateSet('LevelEditor', 'ActorEditor', 'ParticlesEditor', 'ShaderEditor')]
    [string[]]$Editor = @('LevelEditor', 'ActorEditor', 'ParticlesEditor', 'ShaderEditor'),
    [ValidateSet('Smoke', 'Regression', 'Stress')][string]$Mode = 'Regression',
    [ValidateRange(1, 10000)][int]$Iterations = 10,
    [ValidateRange(1, 86400)][int]$TimeoutSeconds = 300
)

$ErrorActionPreference = 'Stop'
$SdkRoot = (Resolve-Path -LiteralPath $SdkRoot).Path
$BinDir = (Resolve-Path -LiteralPath $BinDir).Path
$run = New-Item -ItemType Directory -Path "$PSScriptRoot/../build/editor-autotest/$(Get-Date -Format yyyyMMdd_HHmmss_fff)_$PID"
$root = $run.FullName
$report = Join-Path $root 'results.json'
$results = @()
$links = @()
$repeat = if ($Mode -eq 'Stress') { $Iterations } else { 1 }
$option = if ($Mode -eq 'Smoke') { '-editor_smoke' } else { '-editor_autotest' }
Write-Host "Results in $root"

function Get-SceneSnapshot {
    Get-ChildItem -LiteralPath "$root/rawdata/levels" -Recurse -File | Sort-Object FullName |
        ForEach-Object { "$($_.FullName) $((Get-FileHash -LiteralPath $_.FullName).Hash)" }
}

function Invoke-EditorTest([string]$Name, [int]$Iteration) {
    $timer = [Diagnostics.Stopwatch]::StartNew()
    $process = Start-Process -FilePath "$BinDir/$Name.exe" -WorkingDirectory $root -WindowStyle Hidden -PassThru -ArgumentList "-editor $option -fsltx fs.ltx -silent_error_mode"
    try {
        $timeout = !$process.WaitForExit($TimeoutSeconds * 1000)
        if ($timeout) {
            $process.Kill()
            $process.WaitForExit()
        }
        $code = $process.ExitCode
    }
    finally {
        $process.Dispose()
    }

    $logs = New-Item -ItemType Directory -Path "$root/$Name-$Iteration"
    $events = @()
    foreach ($file in Get-ChildItem -LiteralPath "$root/logs" -File) {
        if ($file.Extension -eq '.log') {
            $events += @(Select-String -LiteralPath $file.FullName -Pattern '^\[EditorAutotest\] (START|PASS|FAIL|WARN) (\S+)' |
                ForEach-Object { $_.Matches[0].Value })
        }
        Move-Item -LiteralPath $file.FullName -Destination $logs.FullName
    }
    $shutdown = $events.Count -gt 1 -and $events[-1] -eq '[EditorAutotest] PASS Shutdown'
    if ($Name -eq 'LevelEditor') {
        if (Compare-Object -ReferenceObject $scene -DifferenceObject @(Get-SceneSnapshot)) {
            $events += '[EditorAutotest] FAIL Level.SourceIntegrity'
        }
        else {
            $events += '[EditorAutotest] PASS Level.SourceIntegrity'
        }
    }
    $events | ForEach-Object { Write-Host $_ }
    # A successful test body alone cannot detect a crash in a destructor.
    $passed = !$timeout -and $code -eq 0 -and ($events -match '\] PASS ').Count -gt 1 -and
        $shutdown -and !($events -match '\] FAIL ')
    [PSCustomObject]@{
        Mode = $Mode
        Editor = $Name
        Iteration = $Iteration
        Passed = $passed
        ExitCode = $code
        TimedOut = $timeout
        Seconds = [Math]::Round($timer.Elapsed.TotalSeconds, 2)
        Events = $events
        Warnings = @($events -match '\] WARN ')
        Logs = $logs.Name
    }
}

try {
    foreach ($dir in 'logs','gamedata/levels','gamedata/spawns','temp','_appdata_ixray_','rawdata/levels','import','savedgames') {
        New-Item -ItemType Directory -Path "$root/$dir" | Out-Null
    }
    # Use the standard SDK layout. Absolute paths would bypass the private output folders.
    $fs = Get-Content -LiteralPath "$SdkRoot/fs.ltx" -Raw
    if ($fs -match '(?m)^\s*\$[^=]+=[^;\r\n]*(?:[A-Za-z]:[\\/]|\\\\|\.\.[\\/])') {
        throw 'Expected a relative SDK fs.ltx'
    }
    Copy-Item -Path "$SdkRoot/fs*.ltx" -Destination $root
    Get-ChildItem -LiteralPath "$SdkRoot/gamedata" -File | Copy-Item -Destination "$root/gamedata"
    if ($Editor -contains 'LevelEditor') {
        Copy-Item -LiteralPath "$SdkRoot/rawdata/levels/l01_escape.level","$SdkRoot/rawdata/levels/l01_escape" -Destination "$root/rawdata/levels" -Recurse
        $scene = @(Get-SceneSnapshot)
    }

    if ($Editor -contains 'ParticlesEditor') {
        Copy-Item -LiteralPath "$PSScriptRoot/../gamedata_soc/particles" -Destination "$root/rawdata" -Recurse
    }

    # Shared assets are input only. Scenes, libraries, preferences and output are local.
    $assets = @('rawdata/groups','rawdata/objects','rawdata/sounds','rawdata/textures','ixr_addons')
    foreach ($dir in Get-ChildItem -LiteralPath "$SdkRoot/gamedata" -Directory) {
        if ($dir.Name -notin 'levels','spawns') { $assets += "gamedata/$($dir.Name)" }
    }
    foreach ($asset in $assets) {
        if (Test-Path -LiteralPath "$SdkRoot/$asset" -PathType Container) {
            $links += New-Item -ItemType Junction -Path "$root/$asset" -Target "$SdkRoot/$asset"
        }
    }

    for ($iteration = 1; $iteration -le $repeat; ++$iteration) {
        foreach ($name in $Editor) {
            Write-Host "Running $name ($iteration/$repeat)"
            $result = Invoke-EditorTest $name $iteration
            $results += $result
            ConvertTo-Json -InputObject $results -Depth 4 | Set-Content -LiteralPath $report
            Write-Host "$name exit=$($result.ExitCode) passed=$($result.Passed) seconds=$($result.Seconds)"
        }
    }
}
finally {
    foreach ($link in $links) {
        if ($link.LinkType -eq 'Junction') {
            $link.Delete($false)
        }
    }
}

if ($results.Count -ne $repeat * $Editor.Count -or $results.Where({ !$_.Passed }).Count) { exit 1 }
