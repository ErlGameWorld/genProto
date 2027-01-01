# Compile gpb (if needed), generate Erlang from proto, compile generated modules.
$ErrorActionPreference = "Stop"
$GpbDir = $PSScriptRoot
$Vendor = Join-Path $GpbDir "vendor"
$ProtoDir = Join-Path $GpbDir "proto"
$GenDir = Join-Path $GpbDir "generated"
# ignore_wellknown_types_directory is mandatory, not optional hardening:
# gpb hard-requires priv/proto3 (sanity_check_installation_wellknown_proto3)
# and resolves it from _build/default/lib/gpb/priv. rebar3 normally symlinks
# _build/default/lib/gpb to the vendor root, so that path is only valid when
# the checkout was built in place -- after a fresh clone or after copying the
# vendor dir across drives (E: -> F:), _build/default/lib/gpb/priv is an EMPTY
# directory and gpb_compile:file/2 aborts before generating anything.
# Turning the option off is harmless here: it only controls whether priv/proto3
# is added to the include path, and bench_heavy.proto imports no
# google/protobuf/* well-known types.
$GpbEbin = Join-Path $Vendor "_build\default\lib\gpb\ebin"
$GpbInclude = Join-Path $Vendor "include"

if (-not (Test-Path $Vendor)) {
    Write-Host "Cloning gpb into vendor/ ..."
    git clone --depth 1 https://github.com/tomas-abrahamsson/gpb (Join-Path $GpbDir "vendor")
}

if (-not (Test-Path (Join-Path $GpbEbin "gpb_compile.beam"))) {
    Write-Host "Building gpb (rebar3 compile) ..."
    Push-Location $Vendor
    try { rebar3 compile }
    finally { Pop-Location }
}

New-Item -ItemType Directory -Force -Path $GenDir | Out-Null
$Proto = Join-Path $ProtoDir "bench_heavy.proto"

Write-Host "Generating bench_heavy_pb.erl from $Proto ..."
Push-Location $GenDir
try {
    $eval = @"
        code:add_patha(""$(($GpbEbin -replace '\\','/'))""),
        code:add_patha(""$(($GpbInclude -replace '\\','/'))""),
        Proto = ""$(($Proto -replace '\\','/'))"",
        Opts = [
            {module_name_suffix, ""_pb""},
            {strings_as_binaries, true},
            {ignore_wellknown_types_directory, true},
            {o_erl, ""$(($GenDir -replace '\\','/'))""},
            {o_hrl, ""$(($GenDir -replace '\\','/'))""}
        ],
        ok = gpb_compile:file(Proto, Opts),
        init:stop().
"@
    erl -noshell -pa $GpbEbin -eval $eval
}
finally { Pop-Location }

Write-Host "Compiling generated modules ..."
Push-Location $GenDir
try {
    erlc -I $GpbInclude -I . bench_heavy_pb.erl
}
finally { Pop-Location }

Write-Host "gpb compile ok: $GenDir"
