#Requires -Version 7.4
[CmdletBinding()]
param(
    [string] $GmpBinaryArchive,
    [string] $GmpSourceArchive,
    [string] $CabalConfig,
    [ValidateRange(1, 64)] [int] $Jobs = 2
)

$ErrorActionPreference = 'Stop'
Set-StrictMode -Version Latest

function Get-Sha256([string] $Path) {
    (Get-FileHash -LiteralPath $Path -Algorithm SHA256).Hash.ToLowerInvariant()
}

function Invoke-Native([string] $Command, [string[]] $Arguments) {
    & $Command @Arguments
    if ($LASTEXITCODE -ne 0) {
        throw "$(Split-Path -Leaf $Command) failed with exit code $LASTEXITCODE."
    }
}

function Get-PinnedArchive($Package, [string] $Provided, [string] $Directory) {
    if ($Provided) {
        $archive = (Resolve-Path -LiteralPath $Provided).ProviderPath
    } else {
        $archive = Join-Path $Directory ([Uri] $Package.url).Segments[-1]
        if (-not (Test-Path -LiteralPath $archive -PathType Leaf)) {
            $partial = "$archive.download"
            try {
                Invoke-WebRequest -Uri $Package.url -OutFile $partial -TimeoutSec 45
                if ((Get-Sha256 $partial) -ne $Package.sha256) {
                    throw "SHA-256 mismatch for $($Package.url)"
                }
                Move-Item -LiteralPath $partial -Destination $archive
            } finally {
                if (Test-Path -LiteralPath $partial -PathType Leaf) {
                    Remove-Item -LiteralPath $partial
                }
            }
        }
    }
    if ((Get-Sha256 $archive) -ne $Package.sha256) {
        throw "SHA-256 mismatch for $archive"
    }
    $archive
}

function Get-PeImports([string] $Inspector, [string] $Path) {
    $report = @(Invoke-Native $Inspector @('--coff-imports', $Path))
    if ('Format: COFF-x86-64' -notin $report) { throw "Expected x64 PE in $Path." }
    $imports = [ordered] @{}
    $record = $null
    foreach ($line in $report) {
        if ($line -match '^\s+Name: (\S+\.dll)$') {
            $record = @{
                address = 0L
                symbols = [System.Collections.Generic.List[string]]::new()
            }
            $imports.Add($Matches[1].ToLowerInvariant(), $record)
        } elseif ($record -and $line -match '^\s+ImportAddressTableRVA: 0x([0-9a-f]+)$') {
            $record.address = [Convert]::ToInt64($Matches[1], 16)
        } elseif ($record -and $line -match '^\s+Symbol: (.*) \(\d+\)$') {
            $record.symbols.Add($Matches[1])
        }
    }
    if ($imports.Count -eq 0) { throw "Could not read PE imports for $Path." }
    $imports
}

function Confirm-GmpThunks([string] $Nm, [string] $Path, $GmpImport) {
    if (-not $GmpImport -or $GmpImport.address -eq 0 -or $GmpImport.symbols.Count -eq 0) {
        throw "$Path must import GMP through libgmp-10.dll."
    }

    $table = @{}
    for ($index = 0; $index -lt $GmpImport.symbols.Count; $index += 1) {
        $table.Add(($GmpImport.address + 8L * $index), $GmpImport.symbols[$index])
    }

    # Get the PE32+ image base and .text mapping to read the code at each COFF symbol.
    $bytes = [IO.File]::ReadAllBytes($Path)
    $pe = [BitConverter]::ToInt32($bytes, 0x3c)
    $optional = $pe + 24
    if ([BitConverter]::ToUInt32($bytes, $pe) -ne 0x4550 -or
        [BitConverter]::ToUInt16($bytes, $optional) -ne 0x20b) {
        throw "Invalid PE32+ header in $Path."
    }
    $base = [BitConverter]::ToInt64($bytes, $optional + 24)
    $section = $optional + [BitConverter]::ToUInt16($bytes, $pe + 20)
    $textRva = 0L
    for ($index = 0; $index -lt [BitConverter]::ToUInt16($bytes, $pe + 6); $index += 1) {
        $header = $section + 40 * $index
        if ([Text.Encoding]::ASCII.GetString($bytes, $header, 8).TrimEnd([char] 0) -eq '.text') {
            $textRva = [long] [BitConverter]::ToUInt32($bytes, $header + 12)
            $textSize = [long] [BitConverter]::ToUInt32($bytes, $header + 16)
            $textOffset = [long] [BitConverter]::ToUInt32($bytes, $header + 20)
            break
        }
    }
    if ($textRva -eq 0) { throw "Missing PE code section in $Path." }

    $symbols = Invoke-Native $Nm @('--defined-only', $Path)
    $thunks = 0
    foreach ($line in $symbols) {
        if ($line -cmatch '^([0-9a-fA-F]+)\s+([A-Za-z])\s+(__gmp\S+)$') {
            $rva = [Convert]::ToInt64($Matches[1], 16) - $base
            $kind = $Matches[2]
            $name = $Matches[3]
            if ($kind -ceq 'I') { continue }
            if ($kind -cne 'T' -or $rva -lt $textRva -or $rva + 6 -gt $textRva + $textSize) {
                throw "Embedded GMP symbol $name in $Path."
            }
            $offset = [int] ($textOffset + $rva - $textRva)
            $target = $rva + 6L + [BitConverter]::ToInt32($bytes, $offset + 2)
            # x64 ff 25 disp32 is an indirect JMP through a RIP-relative IAT slot.
            if ($bytes[$offset] -ne 0xff -or $bytes[$offset + 1] -ne 0x25 -or
                $table[$target] -cne $name) {
                throw "GMP symbol $name in $Path is not a thunk to its DLL import."
            }
            $thunks += 1
        }
    }
    if ($thunks -eq 0) { throw "No GMP thunk symbols remained for audit in $Path." }
    $thunks
}

function Copy-HaskellNotices($Plan, [string[]] $ReleaseUnitIds, [string] $NoticeRoot, [string] $Destination) {
    $units = @{}
    foreach ($unit in $Plan.'install-plan') {
        $units.Add($unit.id, $unit)
    }
    $pending = [System.Collections.Generic.Stack[string]]::new()
    foreach ($id in $ReleaseUnitIds) { $pending.Push($id) }

    $manifest = Get-Content -Raw -LiteralPath (Join-Path $NoticeRoot 'haskell-manifest.json') |
        ConvertFrom-Json
    $notices = @{}
    foreach ($item in $manifest) { $notices.Add("$($item.package)-$($item.version)", $item) }

    $visited = [System.Collections.Generic.HashSet[string]]::new()
    while ($pending.Count -gt 0) {
        $id = $pending.Pop()
        if (-not $visited.Add($id)) { continue }
        $unit = $units[$id]
        if (-not $unit) { throw "Missing Cabal dependency $id." }
        foreach ($dependency in $unit['depends']) { $pending.Push($dependency) }
        if ($unit.'pkg-name' -eq 'haskell-game-io') { continue }
        $package = "$($unit.'pkg-name')-$($unit.'pkg-version')"
        $item = $notices[$package]
        if (-not $item -or $unit.type -ne 'pre-existing') {
            throw "Review the bundled notices for $id before packaging this build."
        }
        foreach ($notice in $item.notices) {
            $original = Join-Path $NoticeRoot $notice.path
            if ((Get-Sha256 $original) -ne $notice.sha256) {
                throw "SHA-256 mismatch for notice $($notice.path)."
            }
            $copy = Join-Path $Destination $notice.path
            $null = New-Item -ItemType Directory -Force -Path (Split-Path -Parent $copy)
            Copy-Item -LiteralPath $original -Destination $copy
        }
        $item
    }
}

if (-not $IsWindows -or [Runtime.InteropServices.RuntimeInformation]::ProcessArchitecture -ne 'X64') {
    throw 'Run this packager from x64 PowerShell on Windows.'
}
$root = (Resolve-Path -LiteralPath (Join-Path $PSScriptRoot '..')).ProviderPath
$work = Join-Path $root '.work/package'
$studioName = 'Haskell-Game-IO-Studio'
$executables = @('gameio', 'gameio-audio-worker', 'last-platform', 'sunbreak', 'gamepads')
$licenseRoot = Join-Path $root 'licenses/windows'
$gmp = Get-Content -Raw -LiteralPath (Join-Path $licenseRoot 'gmp-package.json') | ConvertFrom-Json
$cabal = (Get-Command cabal.exe -CommandType Application).Source
$ghc = (Get-Command ghc.exe -CommandType Application).Source
$compiler = Invoke-Native $ghc @('--numeric-version')
$target = Invoke-Native $ghc @('--print-target-platform')
if ($compiler -ne '9.14.1' -or $target -ne 'x86_64-unknown-mingw32') {
    throw 'This packaging recipe uses the GHC 9.14.1 Windows x64 bindist.'
}
$libdir = Invoke-Native $ghc @('--print-libdir')
$toolchain = Join-Path (Split-Path -Parent $libdir) 'mingw/bin'
$inspector = Join-Path $toolchain 'llvm-readobj.exe'
$strip = Join-Path $toolchain 'llvm-strip.exe'
$nm = Join-Path $toolchain 'llvm-nm.exe'
$tar = (Get-Command tar.exe -CommandType Application).Source

$null = New-Item -ItemType Directory -Force -Path $work
$lock = [IO.File]::Open((Join-Path $work 'package.lock'), 'OpenOrCreate', 'Write', 'None')
try {
    $binaryArchive = Get-PinnedArchive $gmp.binary $GmpBinaryArchive $work
    $sourceArchive = Get-PinnedArchive $gmp.source $GmpSourceArchive $work
    $runtime = Join-Path $work 'msys2'
    $null = New-Item -ItemType Directory -Force -Path $runtime
    $dllMember = 'mingw64/bin/libgmp-10.dll'
    $importMember = 'mingw64/lib/libgmp.dll.a'
    Invoke-Native $tar @('-xf', $binaryArchive, '-C', $runtime, $dllMember, $importMember)
    $importLibrary = (Join-Path $runtime $importMember).Replace('\', '/')

    $project = Join-Path $work 'release.project'
    $packagePath = $root.Replace('\', '/')
    @"
packages: "$packagePath"
active-repositories: :none
write-ghc-environment-files: never
package haskell-game-io
  ghc-options: -optl-Wl,--whole-archive "-optl$importLibrary" -optl-Wl,--no-whole-archive
"@ | Set-Content -LiteralPath $project -Encoding utf8NoBOM

    if ($CabalConfig) {
        $config = (Resolve-Path -LiteralPath $CabalConfig).ProviderPath
    } else {
        $config = Join-Path $work 'cabal.config'
        @'
remote-repo-cache: .work/package/cabal-cache
store-dir: .work/package/cabal-store
logs-dir: .work/package/cabal-logs
'@ | Set-Content -LiteralPath $config -Encoding utf8NoBOM
    }
    $dist = Join-Path $work 'dist'
    $buildOptions = @("--with-compiler=$ghc", '--builddir=.work/package/dist',
        '--project-file=.work/package/release.project')
    Push-Location -LiteralPath $root
    try {
        Invoke-Native $cabal (@("--config-file=$config", 'build', '--offline',
            "--jobs=$Jobs", '--disable-response-files', '--ar-options=--rsp-quoting=posix') +
            $buildOptions + ($executables | ForEach-Object { "exe:$_" })) | Out-Host
    } finally {
        Pop-Location
    }
    $plan = Get-Content -Raw -LiteralPath (Join-Path $dist 'cache/plan.json') |
        ConvertFrom-Json -AsHashtable
    # The UTF-8 plan preserves Unicode paths regardless of Cabal's console code page.
    $components = $plan.'install-plan' | Where-Object { $_.'pkg-name' -eq 'haskell-game-io' }
    $releaseComponents = foreach ($name in $executables) {
        $candidates = @($components | Where-Object { $_['component-name'] -eq "exe:$name" })
        if ($candidates.Count -ne 1 -or -not $candidates[0]['bin-file']) {
            throw "Expected one build-plan executable for exe:$name."
        }
        $candidates[0]
    }

    # Use a new staging directory so trial runs and user files cannot enter the archive.
    $stage = Join-Path $work "stage-$([guid]::NewGuid().ToString('N'))/$studioName"
    $notices = Join-Path $stage 'licenses'
    $sources = Join-Path $stage 'sources'
    $null = New-Item -ItemType Directory -Force -Path $stage, $notices, $sources
    Copy-Item -LiteralPath $releaseComponents.'bin-file' -Destination $stage
    Copy-Item -LiteralPath (Join-Path $runtime $dllMember) -Destination $stage
    Copy-Item -LiteralPath (Join-Path $root 'LICENSE') -Destination $stage
    Copy-Item -LiteralPath (Join-Path $root 'site/assets/station.ico') -Destination $stage
    Copy-Item -LiteralPath (Join-Path $root 'docs/windows-package.md') -Destination (Join-Path $stage 'START-HERE.md')
    Copy-Item -LiteralPath (Join-Path $root 'licenses/audio-codecs.txt') -Destination $notices
    Copy-Item -LiteralPath (Join-Path $licenseRoot 'runtime') -Destination $notices -Recurse
    Copy-Item -LiteralPath (Join-Path $licenseRoot 'gmp-package.json') -Destination $notices
    $sourceName = ([Uri] $gmp.source.url).Segments[-1]
    Copy-Item -LiteralPath $sourceArchive -Destination (Join-Path $sources $sourceName)
    $haskell = @(Copy-HaskellNotices $plan $releaseComponents.id $licenseRoot $notices | Sort-Object package)

    $systemDlls = @('advapi32.dll', 'avrt.dll', 'dbghelp.dll', 'dwmapi.dll',
        'gdi32.dll', 'kernel32.dll', 'msvcrt.dll', 'ntdll.dll', 'ole32.dll',
        'rpcrt4.dll', 'shell32.dll', 'shlwapi.dll', 'user32.dll', 'winmm.dll', 'ws2_32.dll', 'wsock32.dll',
        'xinput1_4.dll')
    $executableFiles = $executables | ForEach-Object { "$_.exe" }
    $audit = foreach ($file in ($executableFiles + 'libgmp-10.dll')) {
        $path = Join-Path $stage $file
        if ($file -like '*.exe') { Invoke-Native $strip @('--strip-debug', $path) }
        $imports = Get-PeImports $inspector $path
        $thunks = 0
        if ($file -like '*.exe') { $thunks = Confirm-GmpThunks $nm $path $imports['libgmp-10.dll'] }
        foreach ($dll in $imports.Keys) {
            if ($dll -ne 'libgmp-10.dll' -and $dll -notin $systemDlls -and $dll -notlike 'api-ms-win-crt-*') {
                throw "Review unexpected PE import $dll in $file before packaging."
            }
        }
        [ordered] @{
            file = $file
            sha256 = Get-Sha256 $path
            imports = @($imports.Keys | Sort-Object)
            gmpImportThunks = $thunks
        }
    }

    $version = $releaseComponents[0].'pkg-version'
    $commit = $null
    $modified = $null
    if ((Get-Command git.exe -ErrorAction SilentlyContinue) -and
        (Test-Path -LiteralPath (Join-Path $root '.git'))) {
        $commit = Invoke-Native 'git.exe' @('-C', $root, 'rev-parse', 'HEAD')
        $modified = [bool] (Invoke-Native 'git.exe' @('-C', $root, 'status', '--porcelain'))
    }
    [ordered] @{
        version = $version
        source = 'https://github.com/M-simplifier/haskell-game-io'
        sourceCommit = $commit
        sourceModified = $modified
        compiler = "ghc-$compiler"
        target = $target
        cabalVersion = $plan.'cabal-version'
        gmp = $gmp
        binaries = $audit
        haskell = $haskell
    } | ConvertTo-Json -Depth 9 | Set-Content -LiteralPath (Join-Path $stage 'BUILD-INFO.json') -Encoding utf8NoBOM

    $zip = Join-Path $work "$studioName-$version-Windows-x64.zip"
    $pendingZip = Join-Path (Split-Path -Parent $stage) 'package.zip'
    [IO.Compression.ZipFile]::CreateFromDirectory($stage, $pendingZip, 'Optimal', $true)
    [IO.File]::Move($pendingZip, $zip, $true)
    $digest = Get-Sha256 $zip
    "$digest  $(Split-Path -Leaf $zip)" | Set-Content -LiteralPath "$zip.sha256" -Encoding ascii
    [pscustomobject] @{ Zip = $zip; SHA256 = $digest; Bytes = (Get-Item -LiteralPath $zip).Length }
} finally {
    $lock.Dispose()
}
