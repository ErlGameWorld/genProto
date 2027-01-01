# 跨语言测试（索引）

完整说明见 **[TESTING.md](./TESTING.md)**，包括：

- 运行环境依赖（Erlang / Node / .NET / Lua）
- `run_all` 步骤流程（正确性 + 性能）
- 向量与 benchmark 产出物
- **`bytes` 类型为什么单独开用例**（32 位长度前缀，见 4.1.3）
- **为何 C# 比 Erlang/TS 慢** 的原因解读

## 快速开始

```powershell
cd test
.\run_all.ps1
```

| 脚本参数 | 含义 |
|----------|------|
| `-SkipBuild` | 跳过 `rebar3 escriptize` |
| `-SkipGen` | 跳过 `genProto` 生成 |
| `-SkipBench` | 跳过性能测试 |

## 主要目录

| 路径 | 内容 |
|------|------|
| `vectors/` | 正确性 hex 向量（`codec_vectors.json` = `codec_test` 的跨语言用例，含 `tbytes`；`proto_<lang>.json` = 各语言编出的字节，`xdecode_<lang>.json` = 各语言解出的数据） |
| `compare_proto_vectors.ts` | 四语言字节一致性比对 |
| `compare_xdecode.ts` | 四语言「A 编码 -> B 解码」数据一致性比对 |
| `check_lua_targets.py` | `lua` 与 `lua51` 两个 target 只能差 `ByteArray.lua` |
| `compare_bytearray_runtimes.py` | 两份 ByteArray（string.pack vs bit+ffi）在两个真实运行时上逐字节对照 |
| `run_luajit.py` | 用 `lupa` 的 LuaJIT 2.1 跑 lua 脚本（本机通常没有 luajit.exe） |
| `tools/bytearray_vectors.lua` | 上面那个对照用的差分脚本（两个运行时共用，含 bool 0/1、越界抛错等边界用例） |
| `bench/results/` | 性能原始 JSON |
| `bench/bench_report.md` | 性能对比表（自动生成） |
| `erl/` `ts/` `cs/` `lua/` `lua51/` | 各语言测试脚本（`lua51/` 是 `lua51` target 的生成物，手写脚本仍从 `../lua` 加载） |
| `gpb/` | gpb Protobuf 对比（`bench_heavy.proto` + `bench_heavy_gpb.erl`） |

协议命名约定见根目录 [README.md](../README.md#协议命名约定)。
