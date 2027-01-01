#!/usr/bin/env bash
# One-click cross-language codec tests for genProto
set -euo pipefail

ROOT="$(cd "$(dirname "$0")/.." && (pwd -W 2>/dev/null || pwd))"
TEST_DIR="$(cd "$(dirname "$0")" && (pwd -W 2>/dev/null || pwd))"
VECTORS_DIR="$TEST_DIR/vectors"
FAILED=()
SKIPPED=()

step() { echo ""; echo "==> $1"; }
skip() { SKIPPED+=("$1: $2"); echo "SKIP: $1 ($2)"; }

mkdir -p "$VECTORS_DIR"

if [[ "${SKIP_BUILD:-}" != "1" ]]; then
  step "Build genProto (rebar3 escriptize)"
  (cd "$ROOT" && rebar3 escriptize)
fi

if [[ "${SKIP_GEN:-}" != "1" ]]; then
  step "Generate code from proto/*.mpdf"
  GEN="$ROOT/_build/default/bin/genProto"
  (cd "$ROOT" && "$GEN" proto \
    erl "$TEST_DIR/erl" "$TEST_DIR/erl" \
    ts  "$TEST_DIR/ts" \
    cs  "$TEST_DIR/cs" \
    lua "$TEST_DIR/lua" \
    lua51 "$TEST_DIR/lua51")
fi

run_or_fail() {
  local label="$1"; shift
  step "$label"
  if "$@"; then return 0; fi
  FAILED+=("$label")
  return 0
}

run_or_fail "Erlang codec_test" bash -c "
  cd '$TEST_DIR/erl' &&
  erlc -I . codec_test.erl protoMsg.erl pb*.erl &&
  erl -noshell -pa . -eval 'codec_test:run(), init:stop().'
"

run_or_fail "Erlang protoTest" bash -c "
  cd '$TEST_DIR/erl' &&
  erlc -I . protoTest.erl &&
  erl -noshell -pa . -eval 'protoTest:run(), init:stop().'
"

if command -v node >/dev/null 2>&1; then
  run_or_fail "TypeScript codec_test" bash -c "
    cd '$TEST_DIR/ts' && node --experimental-strip-types codec_test.ts
  "
  run_or_fail "TypeScript protoTest" bash -c "
    cd '$TEST_DIR/ts' && node --experimental-strip-types protoTest.ts
  "
else
  skip "TypeScript codec_test" "node not found"
  skip "TypeScript protoTest" "node not found"
fi

if command -v dotnet >/dev/null 2>&1; then
  run_or_fail "C# CodecTest" bash -c "
    cd '$TEST_DIR/cs' && dotnet run --project CodecTest.csproj -c Release
  "
  run_or_fail "C# ProtoTest" bash -c "
    cd '$TEST_DIR/cs' && dotnet run --project ProtoTest.csproj -c Release
  "
else
  skip "C# CodecTest" "dotnet not found"
  skip "C# ProtoTest" "dotnet not found"
fi

if command -v lua >/dev/null 2>&1; then
  LUA=lua
elif command -v lua55 >/dev/null 2>&1; then
  LUA=lua55
elif command -v lua54 >/dev/null 2>&1; then
  LUA=lua54
else
  LUA=
fi

if [ -n "$LUA" ]; then
  run_or_fail "Lua codec_test" bash -c "
    cd '$TEST_DIR/lua' && $LUA codec_test.lua
  "
  run_or_fail "Lua protoTest" bash -c "
    cd '$TEST_DIR/lua' && $LUA protoTest.lua
  "
else
  skip "Lua codec_test" "lua/lua55 not found"
  skip "Lua protoTest" "lua/lua55 not found"
fi

# ---- Lua 5.1 / LuaJIT -------------------------------------------------------
# lua51 只是把 ByteArray.lua 换成 bit+ffi 版，pb*.lua 必须一字不差；
# 两份实现再用真实运行时（lua5.5 的 string.pack vs LuaJIT 2.1）逐字节对一遍。
if command -v python >/dev/null 2>&1; then
  run_or_fail "Lua 生成物一致性 (lua vs lua51)" bash -c "
    python '$TEST_DIR/check_lua_targets.py'
  "
  run_or_fail "ByteArray 双运行时字节对照 (lua53 vs LuaJIT)" bash -c "
    python '$TEST_DIR/compare_bytearray_runtimes.py'
  "
  if python -c "import lupa" >/dev/null 2>&1; then
    run_or_fail "LuaJIT codec_test (生成代码跑在 LuaJIT 2.1)" bash -c "
      python '$TEST_DIR/run_luajit.py' '$TEST_DIR/lua51' ../lua/codec_test.lua
    "
  else
    skip "LuaJIT codec_test" "lupa 未安装（python -m pip install lupa）"
  fi
else
  skip "Lua 生成物一致性" "python not found"
  skip "ByteArray 双运行时字节对照" "python not found"
  skip "LuaJIT codec_test" "python not found"
fi

step "Erlang verify cross vectors"
(cd "$TEST_DIR/erl" && erl -noshell -pa . -eval 'codec_test:verify_cross(), init:stop().')

# 四语言各自导出 allType 的实际字节，这里逐字节比对（round-trip 证明不了互通）
if command -v node >/dev/null 2>&1; then
  run_or_fail "Compare all-type bytes across languages" bash -c "
    cd '$TEST_DIR' && node --experimental-strip-types compare_proto_vectors.ts
  "
else
  skip "Compare all-type bytes across languages" "node not found"
fi

# A 语言编码 -> B 语言解码：每种语言都去解另外三语言的字节，把解出来的数据 dump 出来
# （字节相同推不出「对方能读懂」，这一步才验证解码器理解一致）
run_or_fail "Cross decode: Erlang" bash -c "
  cd '$TEST_DIR/erl' && erl -noshell -pa . -eval 'protoTest:cross_decode(), init:stop().'
"

if command -v node >/dev/null 2>&1; then
  run_or_fail "Cross decode: TypeScript" bash -c "
    cd '$TEST_DIR/ts' && node --experimental-strip-types protoTest.ts --cross
  "
else
  skip "Cross decode: TypeScript" "node not found"
fi

if command -v dotnet >/dev/null 2>&1; then
  run_or_fail "Cross decode: C#" bash -c "
    cd '$TEST_DIR/cs' && dotnet run --project ProtoTest.csproj -c Release -- --cross
  "
else
  skip "Cross decode: C#" "dotnet not found"
fi

if [ -n "$LUA" ]; then
  run_or_fail "Cross decode: Lua" bash -c "
    cd '$TEST_DIR/lua' && $LUA protoTest.lua cross
  "
else
  skip "Cross decode: Lua" "lua/lua55 not found"
fi

if command -v node >/dev/null 2>&1; then
  run_or_fail "Compare cross-decode data (4 decoders x 4 sources)" bash -c "
    cd '$TEST_DIR' && node --experimental-strip-types compare_xdecode.ts
  "
else
  skip "Compare cross-decode data (4 decoders x 4 sources)" "node not found"
fi

if [[ "${SKIP_BENCH:-}" != "1" ]]; then
  run_or_fail "Erlang bench_heavy" bash -c "
    cd '$TEST_DIR/erl' &&
    erlc -I . bench_heavy.erl protoMsg.erl pb*.erl &&
    erl -noshell -pa . -eval 'bench_heavy:run(), init:stop().'
  "

  run_or_fail "gpb bench_heavy (protobuf)" bash -c "
    cd '$TEST_DIR/gpb' &&
    bash compile.sh &&
    erlc -I generated -I vendor/include -o . bench_heavy_gpb.erl &&
    erl -noshell -pa generated -pa . -eval 'bench_heavy_gpb:run(), init:stop().'
  "

  if command -v node >/dev/null 2>&1; then
    run_or_fail "TypeScript bench_heavy" bash -c "
      cd '$TEST_DIR/ts' && node --experimental-strip-types bench_heavy.ts
    "
  fi

  if command -v dotnet >/dev/null 2>&1; then
    run_or_fail "C# bench_heavy" bash -c "
      cd '$TEST_DIR/cs' && dotnet run --project BenchHeavy.csproj -c Release
    "
  fi

  if [ -n "${LUA:-}" ]; then
    run_or_fail "Lua bench_heavy" bash -c "
      cd '$TEST_DIR/lua' && $LUA bench_heavy.lua
    "
  fi

  if command -v node >/dev/null 2>&1; then
    run_or_fail "Aggregate bench report" bash -c "
      cd '$TEST_DIR/bench' && node --experimental-strip-types aggregate.ts
    "
  fi
fi

echo ""
echo "========== Summary =========="
if ((${#SKIPPED[@]})); then
  echo "Skipped (${#SKIPPED[@]}):"
  printf '  - %s\n' "${SKIPPED[@]}"
fi
if ((${#FAILED[@]})); then
  echo "Failed (${#FAILED[@]}):"
  printf '  - %s\n' "${FAILED[@]}"
  exit 1
fi
echo "All runnable tests passed."
