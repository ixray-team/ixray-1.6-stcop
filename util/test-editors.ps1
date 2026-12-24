#requires -Version 7.0
# Run real editors against disposable SDK workspaces. Level, Actor and Particle Editors also support Call of Pripyat.
# Requires PowerShell 7 on Windows, an interactive desktop and a built editor configuration.
# Example: pwsh -File util/test-editors.ps1 -SdkRoot D:\Editors\soc\level_editor
# Example: pwsh -File util/test-editors.ps1 -SdkRoot D:\Editors\cop\editors -Mode Monkey -Steps 2500
# Use -Mode Smoke for startup checks or -Mode Stress -Iterations 10 to repeat regression tests.
[CmdletBinding()]
param(
    [Parameter(Mandatory)][string]$SdkRoot,
    [string]$BinDir = "$PSScriptRoot/../build/bin/RelWithDebInfo",
    [ValidateSet('LevelEditor', 'ActorEditor', 'ParticlesEditor', 'ShaderEditor')]
    [string[]]$Editor = @('LevelEditor', 'ActorEditor', 'ParticlesEditor', 'ShaderEditor'),
    [ValidateSet('Smoke', 'Regression', 'Stress', 'Monkey')][string]$Mode = 'Regression',
    [ValidateRange(1, 10000)][int]$Iterations = 10,
    [ValidateRange(1, 2147483647)][int]$Seed = 184729,
    [ValidateRange(1, 1000000)][int]$Steps = 250,
    [ValidateRange(6, 10000)][int]$Cycles = 24,
    [ValidateRange(1, 4096)][int]$MemoryLimitMB = 16,
    [ValidateRange(1, 86400)][int]$TimeoutSeconds = 300
)

$ErrorActionPreference = 'Stop'
if ($Mode -eq 'Monkey') {
    if (!$PSBoundParameters.ContainsKey('Editor')) { $Editor = @('ActorEditor') }
}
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

function Initialize-EditorResources([string]$Path) {
    New-Item -ItemType Directory -Path "$Path/gamedata/configs" | Out-Null
    if (Test-Path -LiteralPath "$SdkRoot/.xrignore") {
        Copy-Item -LiteralPath "$SdkRoot/.xrignore" -Destination $Path
    }
    # Some legacy SDKs ship engine_external.ltx only in the unregistered main addon.
    $main = "$SdkRoot/ixr_addons/!ixr_main"
    if ((Test-Path -LiteralPath $main) -and !(Test-Path -LiteralPath "$main/addon.init")) {
        New-Item -ItemType Directory -Path "$Path/ixr_addons/!ixr_main" | Out-Null
        foreach ($child in Get-ChildItem -LiteralPath $main -Directory) {
            $script:links += New-Item -ItemType Junction -Path "$Path/ixr_addons/!ixr_main/$($child.Name)" -Target $child.FullName
        }
        New-Item -ItemType File -Path "$Path/ixr_addons/!ixr_main/addon.init" | Out-Null
    }
    elseif (Test-Path -LiteralPath "$SdkRoot/ixr_addons") {
        $script:links += New-Item -ItemType Junction -Path "$Path/ixr_addons" -Target "$SdkRoot/ixr_addons"
    }
    Get-ChildItem -LiteralPath "$SdkRoot/gamedata/configs" -File | Copy-Item -Destination "$Path/gamedata/configs"
    foreach ($child in Get-ChildItem -LiteralPath "$SdkRoot/gamedata/configs" -Directory) {
        $script:links += New-Item -ItemType Junction -Path "$Path/gamedata/configs/$($child.Name)" -Target $child.FullName
    }
    if (!(Test-Path -LiteralPath "$Path/gamedata/configs/engine_external.ltx")) {
        Copy-Item -LiteralPath "$main/configs/engine_external.ltx" -Destination "$Path/gamedata/configs"
    }
}

function Initialize-ActorWorkspace([string]$Path) {
    # Exports, backup, thumbnails and LOD generation must never target the SDK.
    foreach ($dir in 'logs','temp','_appdata_ixray_','import','gamedata/meshes','gamedata/textures','rawdata/objects','rawdata/textures/lod','gamedata/textures/lod','savedgames') {
        New-Item -ItemType Directory -Path "$Path/$dir" | Out-Null
    }
    Copy-Item -Path "$SdkRoot/fs*.ltx" -Destination $Path
    Initialize-EditorResources $Path
    Copy-Item -LiteralPath "$PSScriptRoot/../ActorEditorLevel.cform" -Destination $Path
    Get-ChildItem -LiteralPath "$SdkRoot/gamedata" -File | Copy-Item -Destination "$Path/gamedata"
    $fixtures = @{
        'detail/det_list_01' = 'detail/det_list_01'
        'fixture/static' = 'statics/barrel/barrel_close_1'
        'fixture/rig' = 'dynamics/balon/bochka_close_1'
    }
    if (!(Test-Path -LiteralPath "$SdkRoot/rawdata/objects/dynamics/balon/bochka_close_1.object")) {
        $fixtures['fixture/static'] = 'corps/corp_dog'
        $fixtures['fixture/rig'] = 'props/objects/bochka/bochka_close_1'
    }
    foreach ($item in $fixtures.Keys) {
        $target = "$Path/rawdata/objects/$item.object"
        New-Item -ItemType Directory -Path (Split-Path -Parent $target) -Force | Out-Null
        Copy-Item -LiteralPath "$SdkRoot/rawdata/objects/$($fixtures[$item]).object" -Destination $target
    }
    Copy-Item -LiteralPath "$Path/rawdata/objects/detail/det_list_01.object" -Destination "$Path/import/fixture.object"
    @('[ogf]', 'detail\det_list_01 = batch_static', '[omf]', 'animated = batch_motion') |
        Set-Content -Encoding ascii -LiteralPath "$Path/import/actor_autotest.ltx"
    foreach ($dir in 'gamedata','gamedata/textures','rawdata/textures') {
        if (!(Test-Path -LiteralPath "$SdkRoot/$dir" -PathType Container)) { continue }
        if ($dir -ne 'gamedata') {
            Get-ChildItem -LiteralPath "$SdkRoot/$dir" -File | Copy-Item -Destination "$Path/$dir"
        }
        foreach ($child in Get-ChildItem -LiteralPath "$SdkRoot/$dir" -Directory) {
            if ($child.Name -in 'levels','spawns','textures','meshes','configs','lod') { continue }
            $script:links += New-Item -ItemType Junction -Path "$Path/$dir/$($child.Name)" -Target $child.FullName
        }
    }
}

function Get-EditorCommands([string]$SourceFile) {
    $source = Get-Content -LiteralPath "$PSScriptRoot/../src/Editors/$SourceFile" -Raw
    $pattern = '(?m)^\s*REGISTER_(?:SUB_)?CMD_[A-Z]+\s*\(\s*(COMMAND_\w+)'
    $registered = @([regex]::Matches($source, $pattern) | ForEach-Object { $_.Groups[1].Value } | Sort-Object -Unique)
    if (!$registered.Count) { throw "No commands in $SourceFile" }
    return $registered
}

function Get-ActorCoverage([string[]]$Events) {
    $registered = @(Get-EditorCommands 'ActorEditor/UI_ActorMain.cpp')
    $invoked = @($Events -match '\] COVER COMMAND_' | ForEach-Object { ($_ -split ' ')[-1] })
    $stubs = @($Events -match '\] STUB COMMAND_SHOW_CLIPMAKER$' | ForEach-Object { 'COMMAND_SHOW_CLIPMAKER' })
    $covered = @($registered | Where-Object { $_ -in $invoked })
    $missing = @($registered | Where-Object { $_ -notin $covered -and $_ -notin $stubs })
    [PSCustomObject]@{
        Registered = $registered.Count
        Covered = $covered
        Stubs = $stubs
        Missing = $missing
    }
}

function Get-CommandCoverage([string]$SourceFile, [string[]]$Events) {
    $commands = @(Get-EditorCommands $SourceFile)
    $executed = @($Events -match '\] COMMAND COMMAND_\w+$' | ForEach-Object { ($_ -split ' ')[-1] } | Sort-Object -Unique)
    [PSCustomObject]@{
        Registered = $commands.Count
        Covered = $executed
        Missing = @($commands | Where-Object { $_ -notin $executed })
        Unexpected = @($executed | Where-Object { $_ -notin $commands })
    }
}

function Get-LevelCoverage([string[]]$Events) {
    $tools = "$PSScriptRoot/../src/Editors/LevelEditor/Editor/Tools"
    $pattern = 'ClassName\s*\(\s*\)\s*\{\s*return\s*"(\w+)"'
    $registered = @(Get-ChildItem -LiteralPath $tools -Filter '*Tools.h' -Recurse -File |
        Select-String -Pattern $pattern | ForEach-Object { $_.Matches[0].Groups[1].Value } | Sort-Object -Unique)
    if (!$registered.Count) { throw 'Level tool registry is empty' }
    $covered = @($Events -match '\] COVER \w+$' | ForEach-Object { ($_ -split ' ')[-1] } | Sort-Object -Unique)
    [PSCustomObject]@{
        Commands = Get-CommandCoverage 'LevelEditor/Editor/UI_LevelMain.cpp' $Events
        Registered = $registered.Count
        Covered = $covered
        Missing = @($registered | Where-Object { $_ -notin $covered })
        Unexpected = @($covered | Where-Object { $_ -notin $registered })
    }
}

function Get-ParticleCoverage([string[]]$Events) {
    $commands = @(Get-EditorCommands 'ParticleEditor/UI_ParticleMain.cpp')
    $source = Get-Content -LiteralPath "$PSScriptRoot/../src/Editors/ParticleEditor/ParticleEffectActionsImpl.cpp" -Raw
    $table = [regex]::Match($source, '(?s)xr_token2\s+actions_token_impl\s*\[\]\s*=\s*\{(.+?)\};').Groups[1].Value
    $actions = @([regex]::Matches($table, '(?m)^\s*\{\s*"([^"]+)"') | ForEach-Object { "Action.$($_.Groups[1].Value)" })
    if (!$actions.Count) { throw 'Particle action registry is empty' }
    $registered = $commands + $actions
    $covered = @($Events -match '\] COVER ' | ForEach-Object { $_ -replace '^.*\] COVER ', '' } | Sort-Object -Unique)
    [PSCustomObject]@{
        Registered = $registered.Count
        Covered = $covered
        Missing = @($registered | Where-Object { $_ -notin $covered })
        Unexpected = @($covered | Where-Object { $_ -notin $registered })
    }
}

function Invoke-EditorTest([string]$Name, [int]$Iteration) {
    $workspace = $root
    $options = "-editor $option -fsltx fs.ltx -silent_error_mode"
    if ($Name -eq 'ActorEditor') {
        $workspace = "$root/actor-$Iteration"
        Initialize-ActorWorkspace $workspace
        $options += " -actor_seed $Seed -actor_steps $Steps -actor_cycles $Cycles -actor_budget $MemoryLimitMB"
        if ($Mode -eq 'Monkey') { $options += ' -actor_monkey' }
    }
    if ($Name -eq 'LevelEditor') {
        $options += " -level_seed $Seed -level_steps $Steps -level_cycles $Cycles -level_budget $MemoryLimitMB"
        if ($Mode -eq 'Monkey') { $options += ' -level_monkey' }
    }
    if ($Name -eq 'ShaderEditor') {
        $workspace = "$root/shader-$Iteration"
        Initialize-SharedWorkspace $workspace @($Name)
        $options += " -shader_seed $Seed -shader_steps $Steps -shader_cycles $Cycles -shader_budget $MemoryLimitMB -shader_test_save"
        if ($Mode -eq 'Monkey') { $options += ' -shader_monkey' }
    }
    if ($Name -eq 'ParticlesEditor') {
        $workspace = "$root/particles-$Iteration"
        Initialize-SharedWorkspace $workspace @($Name)
        $options += " -particles_seed $Seed -particles_steps $Steps -particles_cycles $Cycles -particles_budget $MemoryLimitMB"
        if ($Mode -eq 'Monkey') { $options += ' -particles_monkey' }
    }
    $timer = [Diagnostics.Stopwatch]::StartNew()
    $process = Start-Process -FilePath "$BinDir/$Name.exe" -WorkingDirectory $workspace -WindowStyle Hidden -PassThru -ArgumentList $options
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
    if ($Name -eq 'ShaderEditor') {
        foreach ($image in 'cube.png', 'terrain.png') {
            if (Test-Path -LiteralPath "$workspace/$image") {
                Move-Item -LiteralPath "$workspace/$image" -Destination $logs.FullName
            }
        }
    }
    foreach ($file in Get-ChildItem -LiteralPath "$workspace/logs" -File) {
        if ($file.Extension -eq '.log') {
            if (Select-String -LiteralPath $file.FullName -Pattern '^FATAL ERROR|^\[error\]Expression' -Quiet) {
                $events += "[EditorAutotest] FAIL $Name.FatalError"
            }
            if ($Name -eq 'ActorEditor' -and (Select-String -LiteralPath $file.FullName -Pattern "^!Can't (write file|set file age):" -Quiet)) {
                $events += '[EditorAutotest] FAIL Actor.Output'
            }
            $events += @(Select-String -LiteralPath $file.FullName -Pattern '^\[EditorAutotest\] (START|PASS|FAIL|WARN|COVER|COMMAND|MEMORY|MONKEY|STUB) (.+)' |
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
    $coverage = $null
    $metrics = $null
    if ($Name -eq 'ShaderEditor' -and ($events -notcontains '[EditorAutotest] PASS Shader.PreviewCube' -or
        !(Test-Path -LiteralPath "$logs/cube.png"))) {
        $events += '[EditorAutotest] FAIL Shader.CubeCapture'
    }
    if ($Name -eq 'ShaderEditor' -and $Mode -in 'Regression','Stress' -and
        ($events -notcontains '[EditorAutotest] PASS Shader.Commands' -or $events -notcontains '[EditorAutotest] PASS Shader.ReloadedCube')) {
        $events += '[EditorAutotest] FAIL Shader.RoundTrip'
    }
    if ($Mode -ne 'Smoke') {
        $suite = $Name -replace 'Editor$', ''
        if ($Mode -ne 'Monkey') {
            $coverage = switch ($suite) {
                'Level' { Get-LevelCoverage $events }
                'Particles' { Get-ParticleCoverage $events }
                'Actor' { Get-ActorCoverage $events }
                'Shader' { Get-CommandCoverage 'ShaderEditor/ui_shadermain.cpp' $events }
            }
            if ($suite -eq 'Level' -and ($coverage.Commands.Missing.Count -or $coverage.Commands.Unexpected.Count)) {
                $events += "[EditorAutotest] FAIL $suite.Commands missing=$($coverage.Commands.Missing -join ',') unexpected=$($coverage.Commands.Unexpected -join ',')"
            }
            if ($coverage.Missing.Count -or $coverage.Unexpected.Count) {
                $events += "[EditorAutotest] FAIL $suite.Coverage missing=$($coverage.Missing -join ',') unexpected=$($coverage.Unexpected -join ',')"
            }
        }
        foreach ($event in $events) {
            if ($event -match '^\[EditorAutotest\] MEMORY cycles=(\d+) privateDelta=(-?\d+) handleDelta=(-?\d+) limitMiB=(\d+)$') {
                $metrics = [PSCustomObject]@{
                    Cycles = [int]$Matches[1]
                    PrivateBytesDelta = [long]$Matches[2]
                    HandleDelta = [long]$Matches[3]
                    LimitMiB = [int]$Matches[4]
                }
            }
        }
        if ($events -notcontains "[EditorAutotest] MONKEY seed=$Seed steps=$Steps" -or
            !$metrics -or $metrics.Cycles -ne $Cycles -or $metrics.LimitMiB -ne $MemoryLimitMB -or
            $events -notcontains "[EditorAutotest] PASS $suite.Memory" -or
            $events -notcontains "[EditorAutotest] PASS $suite.Monkey") {
            $events += "[EditorAutotest] FAIL $suite.StressChecks"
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
        Coverage = $coverage
        Memory = $metrics
        Events = $events
        Warnings = @($events -match '\] WARN ')
        Logs = $logs.Name
    }
}

function Initialize-SharedWorkspace([string]$Root, [string[]]$Editors) {
    foreach ($dir in 'logs','gamedata/levels','gamedata/spawns','temp','_appdata_ixray_','rawdata/levels','import','savedgames') {
        New-Item -ItemType Directory -Path "$root/$dir" | Out-Null
    }
    Copy-Item -Path "$SdkRoot/fs*.ltx" -Destination $root
    Initialize-EditorResources $root
    Get-ChildItem -LiteralPath "$SdkRoot/gamedata" -File | Copy-Item -Destination "$root/gamedata"
    if ($Editors -contains 'LevelEditor') {
        $map = if (Test-Path -LiteralPath "$SdkRoot/rawdata/levels/zaton.level") { 'zaton' } else { 'l01_escape' }
        Copy-Item -LiteralPath "$SdkRoot/rawdata/levels/$map.level","$SdkRoot/rawdata/levels/$map" -Destination "$root/rawdata/levels" -Recurse
        if ($map -eq 'zaton') {
            Copy-Item -LiteralPath "$SdkRoot/rawdata/levels/labx8.level","$SdkRoot/rawdata/levels/labx8" -Destination "$root/rawdata/levels" -Recurse
        }
        $script:scene = @(Get-SceneSnapshot)
    }

    if ($Editors -contains 'ParticlesEditor') {
        Copy-Item -LiteralPath "$PSScriptRoot/../gamedata_soc/particles" -Destination "$root/rawdata" -Recurse
    }

    # Shared assets are input only. Scenes, libraries, preferences and output are local.
    $assets = @('rawdata/groups','rawdata/objects','rawdata/sounds','rawdata/textures')
    foreach ($dir in Get-ChildItem -LiteralPath "$SdkRoot/gamedata" -Directory) {
        if ($dir.Name -notin 'levels','spawns','configs') { $assets += "gamedata/$($dir.Name)" }
    }
    foreach ($asset in $assets) {
        if (Test-Path -LiteralPath "$SdkRoot/$asset" -PathType Container) {
            $script:links += New-Item -ItemType Junction -Path "$root/$asset" -Target "$SdkRoot/$asset"
        }
    }
}

try {
    # Use the standard SDK layout. Absolute paths would bypass the private output folders.
    $fs = Get-Content -LiteralPath "$SdkRoot/fs.ltx" -Raw
    if ($fs -match '(?m)^\s*\$[^=]+=[^;\r\n]*(?:[A-Za-z]:[\\/]|\\\\|\.\.[\\/])') {
        throw 'Expected a relative SDK fs.ltx'
    }
    $shared = @($Editor | Where-Object { $_ -eq 'LevelEditor' })
    if ($shared.Count) {
        Initialize-SharedWorkspace $root $shared
    }

    for ($iteration = 1; $iteration -le $repeat; ++$iteration) {
        foreach ($name in $Editor) {
            Write-Host "Running $name ($iteration/$repeat)"
            $result = Invoke-EditorTest $name $iteration
            $results += $result
            ConvertTo-Json -InputObject $results -Depth 6 | Set-Content -LiteralPath $report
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
