"""lua 与 lua51 两个 target 只能差 ByteArray.lua 一个文件。

两个 target 用的是同一套 pb*.lua（编解码只调 byteArray 的方法名，两种实现的
方法名和字节语义完全一致）。这条不变量要是破了，跨语言向量比对就得对两套
产物分别维护，所以在这里钉死。

用法：python test/check_lua_targets.py
"""

import os
import sys

TEST_DIR = os.path.dirname(os.path.abspath(__file__))
LUA53_DIR = os.path.join(TEST_DIR, "lua")
LUA51_DIR = os.path.join(TEST_DIR, "lua51")
ONLY_DIFF = {"ByteArray.lua"}
GEN_MARK = b"genProto"


def is_generated(path):
    """只比生成物：test/lua 下还有手写的 codec_test.lua / protoTest.lua / bench_heavy.lua，
    它们在 lua51 目录里不存在（跑的时候从 ../lua 加载），不该算差异。"""
    try:
        with open(path, "rb") as f:
            return GEN_MARK in f.readline() + f.readline()
    except OSError:
        return False


def lua_files(directory):
    if not os.path.isdir(directory):
        return None
    return {
        n
        for n in os.listdir(directory)
        if n.endswith(".lua") and is_generated(os.path.join(directory, n))
    }


def main():
    a, b = lua_files(LUA53_DIR), lua_files(LUA51_DIR)
    if a is None or b is None:
        print("SKIP: 缺少 %s 或 %s（先跑一次生成）" % (LUA53_DIR, LUA51_DIR))
        return 0

    failures = []
    only53 = sorted(a - b)
    only51 = sorted(b - a)
    if only53:
        failures.append("只在 lua/ 里: %s" % ", ".join(only53))
    if only51:
        failures.append("只在 lua51/ 里: %s" % ", ".join(only51))

    checked = 0
    for name in sorted(a & b):
        if name in ONLY_DIFF:
            continue
        with open(os.path.join(LUA53_DIR, name), "rb") as f1, open(os.path.join(LUA51_DIR, name), "rb") as f2:
            if f1.read() != f2.read():
                failures.append("%s: 两个 target 内容不同" % name)
        checked += 1

    if failures:
        for f in failures:
            print("  FAIL %s" % f, file=sys.stderr)
        print("check_lua_targets: %d 处不一致" % len(failures), file=sys.stderr)
        return 1

    print("check_lua_targets: %d 个文件逐字节相同（只有 ByteArray.lua 随 target 变）" % checked)
    return 0


if __name__ == "__main__":
    sys.exit(main())
