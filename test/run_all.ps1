#Requires -Version 5.1
<#
.SYNOPSIS
  One-click cross-language codec tests for genProto.

.DESCRIPTION
  1. Build genProto escript (rebar3 escriptize)
  2. Regenerate all language outputs from proto/*.mpdf
  3. Run Erlang round-trip + export vectors + verify cross-lang files
  4. Run TypeScript / C# / Lua tests when runtimes are available

.EXAMPLE
  .\run_all.ps1
  .\run_all.ps1 -SkipBuild
#>
param(
    [switch]$SkipBuild,
    [switch]$SkipGen,
    [switch]$SkipBench
)

$ErrorActionPreference = "Stop"
$Root = Split-Path -Parent $PSScriptRoot
$TestDir = $PSScriptRoot
$VectorsDir = Join-Path $TestDir "vectors"
$Failed = @()
$Skipped = @()

# Reload PATH so newly installed runtimes are visible without restarting the IDE
$env:Path = [System.Environment]::GetEnvironmentVariable("Path", "Machine") + ";" +
            [System.Environment]::GetEnvironmentVariable("Path", "User")

function Write-Step($msg) {
    Write-Host ""
    Write-Host "==> $msg" -ForegroundColor Cyan
}

function Test-Command($name) {
    return [bool](Get-Command $name -ErrorAction SilentlyContinue)
}

# ---- python 解析 -------------------------------------------------------------
# PATH 上的 python 可能是 WindowsApps 的占位符（Get-Command 能命中，但一执行就 9009），
# 所以候选必须真跑一次 -c 才算数，不能只看 Get-Command 有没有结果。
function Get-PythonCandidates {
    $list = @()
    foreach ($name in @("python", "python3", "py")) {
        $cmd = Get-Command $name -ErrorAction SilentlyContinue
        if ($cmd -and $cmd.Source) { $list += $cmd.Source }
    }
    # 便携解释器：versions\<ver> 可能是 Junction，PS 5.1 的 -Recurse 不跟进，
    # 所以这里只列一级目录，再自己拼 python.exe
    $managed = Join-Path $env:USERPROFILE ".workbuddy-ai\binaries\python\versions"
    if (Test-Path $managed) {
        Get-ChildItem $managed -Directory -ErrorAction SilentlyContinue | ForEach-Object {
            $list += (Join-Path $_.FullName "python.exe")
        }
    }
    foreach ($p in @("C:\Python313\python.exe", "C:\Python312\python.exe", "C:\Python311\python.exe")) {
        if (Test-Path $p) { $list += $p }
    }
    return ($list | Select-Object -Unique)
}

function Test-PythonExe($exe) {
    if (-not $exe) { return $false }
    if (-not (Test-Path $exe)) { return $false }
    try {
        $out = & $exe -c "print(1)" 2>$null
        return (($LASTEXITCODE -eq 0) -and ("$out".Trim() -eq "1"))
    }
    catch { return $false }
}

function Resolve-PythonExe {
    foreach ($exe in (Get-PythonCandidates)) {
        if (Test-PythonExe $exe) { return $exe }
    }
    return $null
}

# lupa 只装在某个解释器里，逐个试；都没有就返回 $null（调用方走 SKIP）
function Resolve-LupaPython {
    foreach ($exe in (Get-PythonCandidates)) {
        if (-not (Test-PythonExe $exe)) { continue }
        try {
            & $exe -c "import lupa" 2>$null
            if ($LASTEXITCODE -eq 0) { return $exe }
        }
        catch { }
    }
    return $null
}

function Resolve-LuaExe {
    foreach ($name in @("lua", "lua55", "lua54", "lua53", "luajit")) {
        $cmd = Get-Command $name -ErrorAction SilentlyContinue
        if ($cmd) { return $cmd.Source }
    }
    return $null
}

function Invoke-Step($label, [scriptblock]$Block) {
    Write-Step $label
    try {
        & $Block
        if ($LASTEXITCODE -and $LASTEXITCODE -ne 0) {
            throw "exit code $LASTEXITCODE"
        }
    }
    catch {
        $script:Failed += "$label`: $($_.Exception.Message)"
        Write-Host "FAILED: $label" -ForegroundColor Red
        Write-Host $_.Exception.Message -ForegroundColor Red
    }
}

function Invoke-Skip($label, $reason) {
    $script:Skipped += "$label`: $reason"
    Write-Host "SKIP: $label ($reason)" -ForegroundColor Yellow
}

New-Item -ItemType Directory -Force -Path $VectorsDir | Out-Null

if (-not $SkipBuild) {
    Invoke-Step "Build genProto (rebar3 escriptize)" {
        Push-Location $Root
        try { rebar3 escriptize }
        finally { Pop-Location }
    }
}

if (-not $SkipGen) {
    Invoke-Step "Generate code from proto/*.mpdf" {
        $Gen = Join-Path $Root "_build\default\bin\genProto.cmd"
        if (-not (Test-Path $Gen)) { $Gen = Join-Path $Root "_build\default\bin\genProto" }
        Push-Location $Root
        try {
            & $Gen proto `
                erl (Join-Path $TestDir "erl") (Join-Path $TestDir "erl") `
                ts  (Join-Path $TestDir "ts") `
                cs  (Join-Path $TestDir "cs") `
                lua (Join-Path $TestDir "lua") `
                lua51 (Join-Path $TestDir "lua51")
        }
        finally { Pop-Location }
    }
}

Invoke-Step "Erlang codec_test" {
    Push-Location (Join-Path $TestDir "erl")
    try {
        erlc -I . codec_test.erl protoMsg.erl
        erl -noshell -pa . -eval "codec_test:run(), init:stop()."
    }
    finally { Pop-Location }
}

Invoke-Step "Erlang protoTest" {
    Push-Location (Join-Path $TestDir "erl")
    try {
        erlc -I . protoTest.erl
        erl -noshell -pa . -eval "protoTest:run(), init:stop()."
    }
    finally { Pop-Location }
}

if (Test-Command "node") {
    Invoke-Step "TypeScript codec_test (node)" {
        Push-Location (Join-Path $TestDir "ts")
        try {
            node --experimental-strip-types codec_test.ts
        }
        finally { Pop-Location }
    }

    Invoke-Step "TypeScript protoTest (node)" {
        Push-Location (Join-Path $TestDir "ts")
        try {
            node --experimental-strip-types protoTest.ts
        }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "TypeScript codec_test" "node not found - install Node.js 20+"
    Invoke-Skip "TypeScript protoTest" "node not found - install Node.js 20+"
}

if (Test-Command "dotnet") {
    Invoke-Step "C# CodecTest (dotnet)" {
        Push-Location (Join-Path $TestDir "cs")
        try {
            dotnet run --project CodecTest.csproj -c Release
        }
        finally { Pop-Location }
    }

    Invoke-Step "C# ProtoTest (dotnet)" {
        Push-Location (Join-Path $TestDir "cs")
        try {
            dotnet run --project ProtoTest.csproj -c Release
        }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "C# CodecTest" "dotnet not found - install .NET SDK 8+"
    Invoke-Skip "C# ProtoTest" "dotnet not found - install .NET SDK 8+"
}

$LuaExe = Resolve-LuaExe
if ($LuaExe) {
    Invoke-Step "Lua codec_test ($([System.IO.Path]::GetFileName($LuaExe)))" {
        Push-Location (Join-Path $TestDir "lua")
        try { & $LuaExe codec_test.lua }
        finally { Pop-Location }
    }

    Invoke-Step "Lua protoTest ($([System.IO.Path]::GetFileName($LuaExe)))" {
        Push-Location (Join-Path $TestDir "lua")
        try { & $LuaExe protoTest.lua }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Lua codec_test" "lua/lua55 not found - install Lua 5.4+ and add to PATH"
    Invoke-Skip "Lua protoTest" "lua/lua55 not found - install Lua 5.4+ and add to PATH"
}

# ---- Lua 5.1 / LuaJIT -------------------------------------------------------
# lua51 只换 ByteArray.lua（bit+ffi），pb*.lua 必须一字不差；
# 再用真实运行时（lua5.5 的 string.pack vs LuaJIT 2.1）把两份实现逐字节对一遍。
$PythonExe = Resolve-PythonExe
$LupaPython = Resolve-LupaPython
if ($PythonExe) {
    Write-Host "    python: $PythonExe" -ForegroundColor DarkGray
    Invoke-Step "Lua 生成物一致性 (lua vs lua51)" {
        & $PythonExe (Join-Path $TestDir "check_lua_targets.py")
    }
    # 这个脚本内部要起 LuaJIT（经 lupa），所以优先用带 lupa 的解释器，
    # 否则它只能跑 lua53 那一半并打印 SKIP
    $CmpPython = $PythonExe
    if ($LupaPython) { $CmpPython = $LupaPython }
    Invoke-Step "ByteArray 双运行时字节对照 (lua53 vs LuaJIT)" {
        & $CmpPython (Join-Path $TestDir "compare_bytearray_runtimes.py")
    }
    if ($LupaPython) {
        Invoke-Step "LuaJIT codec_test (生成代码跑在 LuaJIT 2.1)" {
            & $LupaPython (Join-Path $TestDir "run_luajit.py") (Join-Path $TestDir "lua51") "../lua/codec_test.lua"
        }
    }
    else {
        Invoke-Skip "LuaJIT codec_test" "lupa 未安装 (python -m pip install lupa)"
    }
}
else {
    Invoke-Skip "Lua 生成物一致性" "python not found"
    Invoke-Skip "ByteArray 双运行时字节对照" "python not found"
    Invoke-Skip "LuaJIT codec_test" "python not found"
}

# Re-verify cross vectors after other langs exported
Invoke-Step "Erlang verify cross vectors" {
    Push-Location (Join-Path $TestDir "erl")
    try {
        erl -noshell -pa . -eval "codec_test:verify_cross(), init:stop()."
    }
    finally { Pop-Location }
}

# 四语言各自导出 allType 的实际字节，这里逐字节比对（round-trip 证明不了互通）
if (Test-Command "node") {
    Invoke-Step "Compare all-type bytes across languages" {
        Push-Location $TestDir
        try { node --experimental-strip-types compare_proto_vectors.ts }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Compare all-type bytes across languages" "node not found"
}

# A 语言编码 -> B 语言解码：每种语言都去解另外三语言的字节，把解出来的数据 dump 出来
# （字节相同推不出「对方能读懂」，这一步才验证解码器理解一致）
Invoke-Step "Cross decode: Erlang" {
    Push-Location (Join-Path $TestDir "erl")
    try { erl -noshell -pa . -eval "protoTest:cross_decode(), init:stop()." }
    finally { Pop-Location }
}

if (Test-Command "node") {
    Invoke-Step "Cross decode: TypeScript" {
        Push-Location (Join-Path $TestDir "ts")
        try { node --experimental-strip-types protoTest.ts --cross }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Cross decode: TypeScript" "node not found"
}

if (Test-Command "dotnet") {
    Invoke-Step "Cross decode: C#" {
        Push-Location (Join-Path $TestDir "cs")
        try { dotnet run --project ProtoTest.csproj -c Release -- --cross }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Cross decode: C#" "dotnet not found"
}

if ($LuaExe) {
    Invoke-Step "Cross decode: Lua ($([System.IO.Path]::GetFileName($LuaExe)))" {
        Push-Location (Join-Path $TestDir "lua")
        try { & $LuaExe protoTest.lua cross }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Cross decode: Lua" "lua/lua55 not found"
}

if (Test-Command "node") {
    Invoke-Step "Compare cross-decode data (4 decoders x 4 sources)" {
        Push-Location $TestDir
        try { node --experimental-strip-types compare_xdecode.ts }
        finally { Pop-Location }
    }
}
else {
    Invoke-Skip "Compare cross-decode data (4 decoders x 4 sources)" "node not found"
}

if (-not $SkipBench) {
    Invoke-Step "Erlang bench_heavy" {
        Push-Location (Join-Path $TestDir "erl")
        try {
            erlc -I . bench_heavy.erl protoMsg.erl
            erl -noshell -pa . -eval "bench_heavy:run(), init:stop()."
        }
        finally { Pop-Location }
    }

    Invoke-Step "gpb bench_heavy (protobuf)" {
        Push-Location (Join-Path $TestDir "gpb")
        try {
            & (Join-Path $TestDir "gpb\compile.ps1")
            erlc -I generated -I vendor/include -o . bench_heavy_gpb.erl
            erl -noshell -pa generated -pa . -eval "bench_heavy_gpb:run(), init:stop()."
        }
        finally { Pop-Location }
    }

    if (Test-Command "node") {
        Invoke-Step "TypeScript bench_heavy" {
            Push-Location (Join-Path $TestDir "ts")
            try { node --experimental-strip-types bench_heavy.ts }
            finally { Pop-Location }
        }
    }

    if (Test-Command "dotnet") {
        Invoke-Step "C# bench_heavy" {
            Push-Location (Join-Path $TestDir "cs")
            try { dotnet run --project BenchHeavy.csproj -c Release }
            finally { Pop-Location }
        }
    }

    if ($LuaExe) {
        Invoke-Step "Lua bench_heavy ($([System.IO.Path]::GetFileName($LuaExe)))" {
            Push-Location (Join-Path $TestDir "lua")
            try { & $LuaExe bench_heavy.lua }
            finally { Pop-Location }
        }
    }
    elseif (-not (Resolve-LuaExe)) {
        Invoke-Skip "Lua bench_heavy" "lua/lua55 not found"
    }

    if (Test-Command "node") {
        Invoke-Step "Aggregate bench report" {
            Push-Location (Join-Path $TestDir "bench")
            try { node --experimental-strip-types aggregate.ts }
            finally { Pop-Location }
        }
    }
}

Write-Host ""
Write-Host "========== Summary ==========" -ForegroundColor Cyan
if ($Skipped.Count -gt 0) {
    Write-Host "Skipped ($($Skipped.Count)):" -ForegroundColor Yellow
    $Skipped | ForEach-Object { Write-Host "  - $_" }
}
if ($Failed.Count -gt 0) {
    Write-Host "Failed ($($Failed.Count)):" -ForegroundColor Red
    $Failed | ForEach-Object { Write-Host "  - $_" }
    exit 1
}
Write-Host "All runnable tests passed." -ForegroundColor Green
exit 0
