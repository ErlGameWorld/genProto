#!/usr/bin/env bash
set -euo pipefail
# Git Bash 的 pwd 返回 /e/...，直接塞进 erl -eval 时 Windows 版 Erlang 不认（它要 E:/...）。
# pwd -W 只在 Git Bash/MSYS 有，其它平台回落到 pwd。
GPB_DIR="$(cd "$(dirname "$0")" && (pwd -W 2>/dev/null || pwd))"
VENDOR="$GPB_DIR/vendor"
PROTO_DIR="$GPB_DIR/proto"
GEN_DIR="$GPB_DIR/generated"
GPB_EBIN="$VENDOR/_build/default/lib/gpb/ebin"
GPB_INCLUDE="$VENDOR/include"
PROTO="$PROTO_DIR/bench_heavy.proto"
# 必须显式加 ignore_wellknown_types_directory：gpb 会先按 code:lib_dir 推算
# priv/proto3 并强制它存在（sanity_check_installation_wellknown_proto3），但该目录只在
# vendor 源码根有，_build/default/lib/gpb/priv 在「重新 clone」或「跨盘拷贝 vendor」后
# 可能是空的（rebar3 的 _build/.../lib/gpb 本是指向 vendor 根的 symlink，拷贝会退化成
# 残缺目录），此时 gpb_compile:file/2 直接 error 退出、bench 全线失败。
# 关闭它对结果没有影响：该选项只决定要不要把 priv/proto3 放进 include path，而
# bench_heavy.proto 不 import 任何 google/protobuf/*，用不到。

if [[ ! -d "$VENDOR" ]]; then
  echo "Cloning gpb into vendor/ ..."
  git clone --depth 1 https://github.com/tomas-abrahamsson/gpb "$VENDOR"
fi

if [[ ! -f "$GPB_EBIN/gpb_compile.beam" ]]; then
  echo "Building gpb (rebar3 compile) ..."
  (cd "$VENDOR" && rebar3 compile)
fi

mkdir -p "$GEN_DIR"

echo "Generating bench_heavy_pb.erl from $PROTO ..."
erl -noshell -pa "$GPB_EBIN" -eval "
  Proto = \"$PROTO\",
  Opts = [
    {module_name_suffix, \"_pb\"},
    {strings_as_binaries, true},
    {ignore_wellknown_types_directory, true},
    {o_erl, \"$GEN_DIR\"},
    {o_hrl, \"$GEN_DIR\"}
  ],
  ok = gpb_compile:file(Proto, Opts),
  init:stop()."

echo "Compiling generated modules ..."
# 必须 cd 到 GEN_DIR 再编译：erlc 会先搜当前工作目录，而本目录下的 gpb.hrl 是
# gpb 4.8.0 时代给 mytest.erl 存的副本，缺 gpb_oneof.opts，会盖掉 vendor 的 5.x 版本。
(cd "$GEN_DIR" && erlc -I "$GPB_INCLUDE" -I "$GEN_DIR" -o "$GEN_DIR" bench_heavy_pb.erl)

echo "gpb compile ok: $GEN_DIR"
