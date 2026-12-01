<#
.SYNOPSIS
    Regenerates the collection sources from their fpp templates.

.DESCRIPTION
    Every include/<Name>.t90 is preprocessed into src/<Name>.f90, and every
    tests/<name>.t90 into tests/<name>.f90, with:

        fpp -P -I<root>/include <template>.t90 <output>.f90

    fpp is required (not cpp): the templates rely on recursive macro expansion.

    Conditional blocks on the macros listed in -Preserve (default: _R16) are not
    resolved by fpp. Their code is always generated and the guards themselves
    (#ifdef/#ifndef, #else, #endif) are kept in the output, so they are resolved
    later, when the .f90 file is compiled (e.g. by fpm's cpp). To do this, the
    guards are hidden from fpp as comments in a temporary copy of the template
    and restored afterwards; the .t90 files themselves are not modified.

    The raw fpp output contains one blank line for every directive it consumed,
    so the result is cleaned up before it is written:
      - trailing whitespace is removed;
      - blank lines at the start and end of the file are removed;
      - blank lines inside a continued statement (after a line ending in '&') are removed;
      - runs of blank lines are collapsed to at most -MaxBlankLines.

    A short "generated file" comment is added at the top of each output (except
    when the template already starts with its own comment header), and files are
    written as UTF-8 without BOM with CRLF line endings. Files whose content does
    not change are not rewritten.

.PARAMETER Name
    Template names to regenerate (e.g. Deque, Map, custom_types). Default: all.

.PARAMETER Define
    Macros passed to fpp as -D<macro> (or -D<macro>=<value>). A macro cannot be
    both defined and preserved.

.PARAMETER Preserve
    Macros whose #ifdef/#ifndef blocks are kept in the generated sources instead
    of being resolved by fpp. Default: _R16. Pass -Preserve @() to resolve every
    conditional at generation time.

.PARAMETER MaxBlankLines
    Maximum number of consecutive blank lines kept in the output. Default: 1.

.PARAMETER Fpp
    Path to the fpp executable. Default: fpp from PATH, then the Intel oneAPI install.

.PARAMETER WhatIf
    Shows which files would be regenerated without writing anything.

.EXAMPLE
    ./tools/Update-Collections.ps1

.EXAMPLE
    ./tools/Update-Collections.ps1 -Name List,Map

.EXAMPLE
    ./tools/Update-Collections.ps1 -Preserve @()   # resolve _R16 now (real128 collections omitted)
#>
param(
    [string[]]$Name,

    [string[]]$Define = @(),

    [string[]]$Preserve = @('_R16'),

    [ValidateRange(0, 10)]
    [int]$MaxBlankLines = 1,

    [string]$Fpp,

    [switch]$WhatIf
)

$ErrorActionPreference = 'Stop'

$root = Split-Path -Parent $PSScriptRoot
$include = Join-Path $root 'include'

$Preserve = @($Preserve | Where-Object { $_ })
$definedNames = @($Define | ForEach-Object { ($_ -split '=', 2)[0] })
$conflict = @($Preserve | Where-Object { $definedNames -contains $_ })
if ($conflict) {
    throw "Macro(s) both defined and preserved: $($conflict -join ', '). Use -Preserve @() to resolve them with fpp."
}

# ---------------------------------------------------------------------------
# Locate fpp
# ---------------------------------------------------------------------------
if (-not $Fpp) {
    $cmd = Get-Command fpp -ErrorAction SilentlyContinue
    if ($cmd) {
        $Fpp = $cmd.Source
    } else {
        $candidates = @(
            "${env:ProgramFiles(x86)}\Intel\oneAPI\compiler\latest\bin\fpp.exe",
            "$env:ProgramFiles\Intel\oneAPI\compiler\latest\bin\fpp.exe"
        )
        $Fpp = $candidates | Where-Object { Test-Path $_ } | Select-Object -First 1
    }
}
if (-not $Fpp -or -not (Test-Path $Fpp)) {
    throw "fpp not found. Put it on PATH or pass -Fpp <path-to-fpp.exe>."
}

# ---------------------------------------------------------------------------
# Templates: include/*.t90 -> src/*.f90, tests/*.t90 -> tests/*.f90
# ---------------------------------------------------------------------------
$jobs = @()
foreach ($map in @(@{ From = 'include'; To = 'src' }, @{ From = 'tests'; To = 'tests' })) {
    $dir = Join-Path $root $map.From
    if (-not (Test-Path $dir)) { continue }
    foreach ($t in Get-ChildItem -Path $dir -Filter *.t90 -File) {
        $jobs += [pscustomobject]@{
            Name     = $t.BaseName
            Template = $t.FullName
            Output   = Join-Path (Join-Path $root $map.To) ($t.BaseName + '.f90')
            Relative = "$($map.From)/$($t.Name)"
        }
    }
}

if ($Name) {
    $unknown = $Name | Where-Object { $n = $_; -not ($jobs | Where-Object { $_.Name -ieq $n }) }
    if ($unknown) {
        throw "Unknown template(s): $($unknown -join ', '). Available: $(($jobs.Name | Sort-Object) -join ', ')"
    }
    $jobs = $jobs | Where-Object { $Name -icontains $_.Name }
}

if (-not $jobs) {
    Write-Host 'No templates found.' -ForegroundColor DarkGray
    exit
}

# ---------------------------------------------------------------------------
# Blank-line cleanup
# ---------------------------------------------------------------------------
function Format-Generated {
    param([string[]]$Lines, [int]$MaxBlank)

    $out = New-Object System.Collections.Generic.List[string]
    $blank = 0
    $continued = $false

    foreach ($raw in $Lines) {
        $line = $raw.TrimEnd()
        if ($line.Length -eq 0) {
            # drop leading blanks and blanks inside a continued statement
            if ($out.Count -eq 0 -or $continued) { continue }
            $blank++
            if ($blank -le $MaxBlank) { $out.Add('') }
            continue
        }
        $blank = 0
        $out.Add($line)
        # a code line ending in '&' continues; comment lines do not change the state
        if (-not $line.TrimStart().StartsWith('!')) {
            $continued = $line.EndsWith('&')
        }
    }
    while ($out.Count -gt 0 -and $out[$out.Count - 1].Length -eq 0) {
        $out.RemoveAt($out.Count - 1)
    }
    return , $out.ToArray()
}

# ---------------------------------------------------------------------------
# Preserved conditionals
# ---------------------------------------------------------------------------
# Comment prefix used to hide a directive from fpp. fpp copies comments to its
# output, where Restore-Directives turns them back into directives.
$keepMarker = '!@keep@'

function Protect-Directives {
    <# Comments out the #ifdef/#ifndef/#else/#endif lines of blocks on preserved macros. #>
    param([string[]]$Lines, [string[]]$Macros)

    if (-not $Macros) { return , $Lines }
    $stack = New-Object System.Collections.Generic.Stack[bool]
    $out = New-Object System.Collections.Generic.List[string]
    foreach ($line in $Lines) {
        if ($line -match '^\s*#\s*(ifdef|ifndef)\s+(\w+)') {
            $keep = $Macros -contains $Matches[2]
            $stack.Push($keep)
        } elseif ($line -match '^\s*#\s*if\b') {
            $keep = $false
            $stack.Push($keep)
        } elseif ($line -match '^\s*#\s*(else|elif)\b') {
            if ($stack.Count -eq 0) { throw "Unbalanced #$($Matches[1])" }
            $keep = $stack.Peek()
            if ($keep -and $Matches[1] -eq 'elif') {
                throw "#elif inside a preserved block is not supported: $line"
            }
        } elseif ($line -match '^\s*#\s*endif\b') {
            if ($stack.Count -eq 0) { throw 'Unbalanced #endif' }
            $keep = $stack.Pop()
        } else {
            $out.Add($line)
            continue
        }
        if ($keep) { $out.Add($keepMarker + $line.Trim()) } else { $out.Add($line) }
    }
    if ($stack.Count -ne 0) { throw 'Unterminated #if block' }
    return , $out.ToArray()
}

function Restore-Directives {
    param([string[]]$Lines)

    return , @($Lines | ForEach-Object {
        $trimmed = $_.TrimStart()
        if ($trimmed.StartsWith($keepMarker)) { $trimmed.Substring($keepMarker.Length) } else { $_ }
    })
}

# ---------------------------------------------------------------------------
# Generate
# ---------------------------------------------------------------------------
$utf8 = New-Object System.Text.UTF8Encoding($false)
$defines = $Define | ForEach-Object { "-D$_" }
$tmp = [System.IO.Path]::GetTempFileName()
$tmpTemplate = Join-Path ([System.IO.Path]::GetTempPath()) ("collections_$([guid]::NewGuid()).t90")
$failed = 0

try {
    foreach ($job in $jobs) {
        if ($WhatIf) {
            Write-Host "Would regenerate: $($job.Relative) -> $($job.Output)" -ForegroundColor Yellow
            continue
        }

        # The template is preprocessed from a temporary copy, so its own folder is
        # added to the include path for quoted includes relative to the template.
        $source = Protect-Directives -Lines ([System.IO.File]::ReadAllLines($job.Template)) -Macros $Preserve
        [System.IO.File]::WriteAllLines($tmpTemplate, $source, $utf8)

        $templateDir = Split-Path -Parent $job.Template
        $fppArgs = @('-P', "-I$templateDir", "-I$include") + $defines + @($tmpTemplate, $tmp)
        $messages = & $Fpp @fppArgs 2>&1
        if ($LASTEXITCODE -ne 0) {
            Write-Host "FAILED   $($job.Relative)" -ForegroundColor Red
            $messages | ForEach-Object { Write-Host "         $_" -ForegroundColor Red }
            $failed++
            continue
        }

        $lines = Restore-Directives -Lines ([System.IO.File]::ReadAllLines($tmp))
        $lines = Format-Generated -Lines $lines -MaxBlank $MaxBlankLines

        if ($lines.Count -gt 0 -and -not $lines[0].StartsWith('!')) {
            $header = @(
                "! Generated from $($job.Relative) by tools/Update-Collections.ps1.",
                '! Do not edit: change the template and regenerate.',
                ''
            )
            $lines = $header + $lines
        }

        $content = ($lines -join "`r`n") + "`r`n"
        $current = if (Test-Path $job.Output) { [System.IO.File]::ReadAllText($job.Output) } else { $null }

        if ($content -ceq $current) {
            Write-Host "unchanged $($job.Relative)" -ForegroundColor DarkGray
        } else {
            [System.IO.File]::WriteAllText($job.Output, $content, $utf8)
            Write-Host "updated   $($job.Relative) -> $([System.IO.Path]::GetFileName($job.Output)) ($($lines.Count) lines)" -ForegroundColor Green
        }
    }
} finally {
    Remove-Item $tmp, $tmpTemplate -ErrorAction SilentlyContinue
}

if ($failed -gt 0) {
    exit 1
}
