"""ByteArray 双运行时字节对照：lua target（string.pack）vs lua51 target（bit+ffi）。

两个 target 生成的 pb*.lua 是同一份文件，真正会变的只有 ByteArray.lua，
所以这个脚本直接对 ByteArray 做差分：同一组值、两份实现、两个真实运行时，
输出必须逐行一致。

覆盖：
  1. 标量/列表用例逐字节比对（含 bool 的 0/1、number 当 string、2^63 越界抛错的一致性）；
  2. 生成标记：lua 目录必须是 target=lua53/impl=pack，lua51 必须是 target=lua51/impl=luajit；
  3. 反向验证：把 lua51 的 ByteArray.lua 丢给 lua5.5 必须加载失败（没有 bit），
     说明两份实现确实不同、不是同一个文件跑了两遍。

用法：python test/compare_bytearray_runtimes.py
"""

import os
import shutil
import subprocess
import sys
import tempfile

TEST_DIR = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(TEST_DIR)
SCRIPT = os.path.join(TEST_DIR, "tools", "bytearray_vectors.lua")
LUA53_DIR = os.path.join(TEST_DIR, "lua")
LUA51_DIR = os.path.join(TEST_DIR, "lua51")


def find_lua53():
    env = os.environ.get("LUA")
    if env and shutil.which(env):
        return shutil.which(env)
    for name in ("lua5.5", "lua55", "lua5.4", "lua54", "lua5.3", "lua53", "lua"):
        found = shutil.which(name)
        if found:
            return found
    return None


def run_lua53(lua, workdir, out_path):
    proc = subprocess.run(
        [lua, SCRIPT, out_path],
        cwd=workdir,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    if proc.stdout.strip():
        print(proc.stdout.strip())
    if proc.returncode != 0:
        print(proc.stderr.strip(), file=sys.stderr)
    return proc.returncode == 0


def run_luajit(workdir, out_path):
    proc = subprocess.run(
        [sys.executable, os.path.join(TEST_DIR, "run_luajit.py"), workdir, SCRIPT, out_path],
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    if proc.stdout.strip():
        print(proc.stdout.strip())
    if proc.returncode == 3:
        print("SKIP: lupa 未安装（python -m pip install lupa）")
        return None
    if proc.returncode != 0:
        print(proc.stderr.strip(), file=sys.stderr)
        return False
    return True


def read_cases(path):
    with open(path, "r", encoding="utf-8") as f:
        lines = [ln.rstrip("\n") for ln in f if ln.strip()]
    header = lines[0]
    cases = {}
    order = []
    for ln in lines[1:]:
        name, _, hexval = ln.partition("\t")
        cases[name] = hexval
        order.append(name)
    return header, cases, order


def main():
    lua = find_lua53()
    if not lua:
        print("SKIP: 找不到 lua5.5 / lua5.4 / lua5.3（5.3 版 ByteArray 需要 string.pack）")
        return 0

    tmp = tempfile.mkdtemp(prefix="genproto_ba_")
    out53 = os.path.join(tmp, "ba53.txt")
    out51 = os.path.join(tmp, "ba51.txt")

    print("ByteArray 双运行时字节对照")
    if not run_lua53(lua, LUA53_DIR, out53):
        print("FAIL: lua53 侧跑不过", file=sys.stderr)
        return 1
    ok51 = run_luajit(LUA51_DIR, out51)
    if ok51 is None:
        return 0
    if not ok51:
        print("FAIL: LuaJIT 侧跑不过", file=sys.stderr)
        return 1

    head53, cases53, order53 = read_cases(out53)
    head51, cases51, order51 = read_cases(out51)

    failures = []
    if "target=lua53 impl=pack" not in head53:
        failures.append("lua 目录的生成标记不对: %s" % head53)
    if "target=lua51 impl=luajit" not in head51:
        failures.append("lua51 目录的生成标记不对: %s" % head51)
    if order53 != order51:
        failures.append("两侧用例集不一致")

    for name in order53:
        a, b = cases53.get(name), cases51.get(name)
        if a is None or b is None:
            failures.append("%s: 一侧缺失" % name)
        elif a != b:
            failures.append("%s: lua53=%s lua51=%s" % (name, a, b))

    # 反向验证：lua51 的 ByteArray.lua 在 5.3 上必须加载失败
    probe = subprocess.run(
        [lua, "-e", 'dofile("ByteArray.lua")'],
        cwd=LUA51_DIR,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
    )
    if probe.returncode == 0:
        failures.append("lua51 的 ByteArray.lua 在 lua5.5 上居然加载成功了（应当报没有 bit）")

    if failures:
        print("", file=sys.stderr)
        for f in failures:
            print("  FAIL %s" % f, file=sys.stderr)
        print("compare_bytearray_runtimes: %d 处不一致" % len(failures), file=sys.stderr)
        return 1

    print("")
    print("compare_bytearray_runtimes: %d cases identical (lua53 string.pack vs lua51 bit+ffi)" % len(order53))
    shutil.rmtree(tmp, ignore_errors=True)
    return 0


if __name__ == "__main__":
    sys.exit(main())
