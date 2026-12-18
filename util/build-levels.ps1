# Run Level Editor's Make All once per scene. No external compilers are launched.
[CmdletBinding()]
param(
    [string]$SdkRoot,
    [string]$EditorPath,
    [Parameter(Position = 0, ValueFromRemainingArguments = $true)]
    [string[]]$Levels
)
$ErrorActionPreference = 'Stop'
if (!$SdkRoot) { $SdkRoot = $PSScriptRoot }
$SdkRoot = (Resolve-Path -LiteralPath $SdkRoot).Path.TrimEnd('\')
if (!$EditorPath) { $EditorPath = Join-Path $SdkRoot 'bins\LevelBatch\LevelEditor.exe' }
$EditorPath = (Resolve-Path -LiteralPath $EditorPath).Path
$maps = Join-Path $SdkRoot 'rawdata\levels'
$game = Join-Path $SdkRoot 'gamedata'
$target = Join-Path $game 'levels'
$run = 'batch_' + (Get-Date -Format 'yyyyMMdd_HHmmss_fff')
$stage = Join-Path $game $run
$logs = Join-Path $SdkRoot "logs\$run"
$settings = Join-Path $SdkRoot "temp\$run"
$backup = Join-Path $SdkRoot "backup\$run"

if (!$Levels) {
    $Levels = @(Get-ChildItem -LiteralPath $maps -File -Filter '*.level' |
        Where-Object { $_.BaseName -notmatch '^mp_' } | Sort-Object BaseName |
        Select-Object -ExpandProperty BaseName)
}
$names = foreach ($entry in ($Levels -split ',')) {
    $name = $entry.Trim() -replace '\.level$',''
    if ($name -eq 'l03u_agr_underground' -and !(Test-Path -LiteralPath "$maps\$name.level")) { $name = 'l03u_agroprom' }
    if ($name -notmatch '^[a-zA-Z0-9_-]{1,127}$' -or !(Test-Path -LiteralPath "$maps\$name.level" -PathType Leaf)) {
        throw "Invalid scene or missing .level file - $name"
    }
    $name.ToLowerInvariant()
}
$names = @($names | Select-Object -Unique)
if (!$names.Count) { throw "No scenes in $maps" }
$arguments = "-editor -fsltx $run.ltx -build_levels " + ($names -join ',')
if (($arguments.Length + $EditorPath.Length) -gt 490) { throw 'Too many names for xrCore. Split the list into smaller batches.' }

# Keep editor settings and build output separate until all exports pass.
$encoding = [Text.Encoding]::GetEncoding(28591)
$fs = [IO.File]::ReadAllText("$SdkRoot\fs.ltx", $encoding)
function Set-BatchPath([string]$Key, [string]$Value) {
    $pattern = '(?m)^\$' + $Key + '\$[ \t]*=[^\r\n]*'
    if ([regex]::Matches($script:fs,$pattern).Count -ne 1) { throw "Missing or duplicate path in fs.ltx - $Key" }
    $script:fs = [regex]::Replace($script:fs,$pattern,{ param($m) '$'+$Key+'$ = '+$Value })
}
Set-BatchPath 'game_levels' ('true| false| $game_data$| '+$run+'\')
Set-BatchPath 'app_data_root' ('true| false| $fs_root$| temp\'+$run+'\')
Set-BatchPath 'logs' ('true| false| $sdk_root$| logs\'+$run+'\| *.err| Log files')
foreach ($dir in @($settings,$stage,$logs)) {
    if (Test-Path -LiteralPath $dir) { throw "Directory already exists - $dir" }
    [void][IO.Directory]::CreateDirectory($dir)
}
foreach ($file in 'level.json','user_editor.ltx','level_imgui.ini') {
    $source = Join-Path $SdkRoot "_appdata_ixray_\$file"
    if (Test-Path -LiteralPath $source) { Copy-Item -LiteralPath $source -Destination $settings }
}
$config = Join-Path $SdkRoot "$run.ltx"
if (Test-Path -LiteralPath $config) { throw "File already exists - $config" }
[IO.File]::WriteAllText($config,$fs,$encoding)
Write-Host "Make All ($($names.Count)) - $($names -join ', ')"
Write-Host "Logs - $logs"
$process = Start-Process -FilePath $EditorPath -WorkingDirectory $SdkRoot -ArgumentList $arguments -WindowStyle Hidden -PassThru
$null = $process.Handle
$seen = 0
do {
    $done = $process.WaitForExit(1500)
    $log = Get-ChildItem -LiteralPath $logs -Filter 'leveleditor*.log' | Select-Object -First 1
    if ($log) {
        $events = @(Select-String -LiteralPath $log.FullName -Pattern '\[LevelBuild\]|^! .*ERROR|^!.*failed' -Encoding Default)
        while ($seen -lt $events.Count) { Write-Host $events[$seen].Line; $seen++ }
    }
} until ($done)
$process.WaitForExit()
Move-Item -LiteralPath $config -Destination $logs
if ($log) {
    Select-String -LiteralPath $log.FullName -Pattern '^!|invalid face|error:|failed|not found|skipping empty' -Encoding Default |
        ForEach-Object { $_.Line } | Set-Content -LiteralPath "$logs\diagnostics.txt" -Encoding UTF8
}
if ($process.ExitCode -ne 0 -or !$log) { throw "Export failed ($($process.ExitCode)). See $logs" }
$built = @(Select-String -LiteralPath $log.FullName -Pattern '^\[LevelBuild\] OK ([a-zA-Z0-9_-]+)$' |
    ForEach-Object { $_.Matches[0].Groups[1].Value })
if ($built.Count -ne $names.Count -or @($built | Sort-Object -Unique).Count -ne $names.Count) {
    throw "Incomplete export or duplicate destination. Check $logs"
}
$report = for ($i = 0; $i -lt $built.Count; $i++) {
    $id = $built[$i]
    $from = Join-Path $stage $id
    if (!(Test-Path -LiteralPath $from -PathType Container)) { throw "Missing output folder - $id" }
    foreach ($file in 'build.prj','build.aimap','level.ltx','level.game','level.spawn','level_stat.txt') {
        if ((Get-Item -LiteralPath "$from\$file").Length -le 0) { throw "Empty output - $id\$file" }
    }
    [pscustomobject]@{Scene=$names[$i]; Folder=$id; ProjectBytes=(Get-Item -LiteralPath "$from\build.prj").Length}
}
$report | Export-Csv -LiteralPath "$logs\levels.csv" -NoTypeInformation -Encoding UTF8

# Swap only verified directories on the same drive. Preserve previous outputs.
[void][IO.Directory]::CreateDirectory($target)
[void][IO.Directory]::CreateDirectory($backup)
foreach ($root in @($game,$stage,$target,$backup)) {
    if ((Get-Item -LiteralPath $root).Attributes -band [IO.FileAttributes]::ReparsePoint) { throw "Unexpected link - $root" }
}
foreach ($id in $built) {
    $from = Join-Path $stage $id
    $to = Join-Path $target $id
    $old = Join-Path $backup $id
    foreach ($path in @($from,$to,$old)) {
        if ([IO.Path]::GetFullPath($path) -ne $path -or !(($path).StartsWith($SdkRoot + '\',[StringComparison]::OrdinalIgnoreCase))) {
            throw "Unexpected output path - $path"
        }
        if ((Test-Path -LiteralPath $path) -and ((Get-Item -LiteralPath $path).Attributes -band [IO.FileAttributes]::ReparsePoint)) {
            throw "Unexpected link - $path"
        }
    }
    if (Test-Path -LiteralPath $to) { [IO.Directory]::Move($to,$old) }
    try { [IO.Directory]::Move($from,$to) }
    catch {
        if ((Test-Path -LiteralPath $old) -and !(Test-Path -LiteralPath $to)) { [IO.Directory]::Move($old,$to) }
        throw
    }
}
[IO.Directory]::Delete($stage,$false)
$report | Format-Table -AutoSize
Write-Host "Ready for compilation - $target"
Write-Host "Previous output - $backup"
