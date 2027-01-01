"""在真正的 LuaJIT 2.1 里跑一个 lua 脚本。

本机（以及 CI 上的 Windows 机器）通常只有 lua5.5.exe，没有 luajit.exe，
而客户端 yzyCli 的 tolua.dll 是 LuaJIT 2.1 —— 所以 5.1 版的 ByteArray 必须在
真 LuaJIT 上验证，不能只靠 5.3 + shim 糊过去。

lupa 的 luajit21 模块就是官方 LuaJIT 2.1 源码编进来的，和客户端同一个语言基线。

用法：
    python test/run_luajit.py <工作目录> <脚本> [输出文件]

脚本按 cwd 相对路径 dofile（所以 ByteArray.lua 从工作目录取）；
给了输出文件时通过全局 OUT 传给脚本。
"""

import os
import sys


def main(argv):
    if len(argv) < 3:
        print(__doc__, file=sys.stderr)
        return 2

    workdir, script = argv[1], argv[2]
    out_path = argv[3] if len(argv) > 3 else None

    try:
        from lupa import luajit21
    except ImportError:
        print("SKIP: lupa 未安装（python -m pip install lupa）", file=sys.stderr)
        return 3

    os.chdir(workdir)
    rt = luajit21.LuaRuntime(unpack_returned_tuples=True)
    if out_path:
        rt.globals()["OUT"] = os.path.abspath(out_path)

    try:
        rt.execute("dofile(%r)" % script)
    except Exception as exc:  # noqa: BLE001 - Lua 错误统一按失败处理
        print("LuaJIT error: %s" % exc, file=sys.stderr)
        return 1

    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
