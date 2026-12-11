[CmdletBinding(SupportsShouldProcess = $true, ConfirmImpact = 'Medium')]
param()

Set-StrictMode -Version Latest
$ErrorActionPreference = 'Stop'

$RepositoryRoot = [System.IO.Path]::GetFullPath($PSScriptRoot)
$BuildDirectory = [System.IO.Path]::GetFullPath((Join-Path -Path $RepositoryRoot -ChildPath 'build'))
$ExpectedBuildDirectory = $RepositoryRoot.TrimEnd([System.IO.Path]::DirectorySeparatorChar) +
    [System.IO.Path]::DirectorySeparatorChar + 'build'

if (-not $BuildDirectory.Equals($ExpectedBuildDirectory, [System.StringComparison]::OrdinalIgnoreCase))
{
    throw "Refusing to remove an unexpected path: $BuildDirectory"
}

if (-not (Test-Path -LiteralPath $BuildDirectory))
{
    Write-Host "Build cache is already clean: $BuildDirectory"
    return
}

$BuildItem = Get-Item -LiteralPath $BuildDirectory -Force
if (-not $BuildItem.PSIsContainer)
{
    throw "The build path is not a directory: $BuildDirectory"
}

if (($BuildItem.Attributes -band [System.IO.FileAttributes]::ReparsePoint) -ne 0)
{
    throw "Refusing to remove a build directory that is a reparse point: $BuildDirectory"
}

if ($PSCmdlet.ShouldProcess($BuildDirectory, 'Remove the generated build directory'))
{
    Remove-Item -LiteralPath $BuildDirectory -Recurse -Force
    Write-Host "Build cache removed: $BuildDirectory"
}
