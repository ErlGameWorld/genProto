# genProto 跨语言测试指南

本文档说明 `test/` 目录下 **正确性测试** 与 **性能测试** 的环境依赖、执行流程、产出物，以及结果解读。仓库根目录 [README.md](../README.md) 侧重协议格式与 genProto 用法；本文档专注测试本身。

---

## 1. 目录概览

```
test/
  run_all.ps1 / run_all.sh     # 一键：构建 → 生成 → 正确性 → 性能 → 汇总
  TESTING.md                   # 本文档
  README.md                    # 简要索引（指向本文档）

  vectors/                     # 正确性：跨语言 hex 向量
  bench/
    results/                   # 性能：各语言 JSON 原始数据
    bench_report.md            # 性能对比表（自动生成）
    bench_summary.json
    aggregate.ts               # 汇总脚本

  compare_proto_vectors.ts     # 四语言 allType 字节一致性比对
  compare_xdecode.ts           # 四语言「A 编码 -> B 解码」数据一致性比对

  erl/   codec_test.erl, protoTest.erl, bench_heavy.erl
  ts/    codec_test.ts,  protoTest.ts,  bench_heavy.ts
  cs/    CodecTest.*,    ProtoTest.*,   BenchHeavy.*
  lua/   codec_test.lua, protoTest.lua, bench_heavy.lua
```

协议文件：

| 文件 | 用途 |
|------|------|
| `proto/0_test.mpdf` | 基础类型、map/oneof/binary/bytes 正确性 |
| `proto/2_combo.mpdf` | 组合矩阵、codegen 回归 |
| `proto/3_bench.mpdf` | 性能负载 `tBenchHeavy`（msgId 3002） |

---

## 2. 运行环境

### 2.1 必需

| 组件 | 版本建议 | 用途 |
|------|----------|------|
| **Erlang/OTP** | 系统已装 `erl` / `erlc` | 生成器宿主、正确性枢纽、性能 baseline |
| **rebar3** | 用于 `rebar3 escriptize` | 构建 `genProto` 可执行文件 |

### 2.2 可选（未安装则脚本 SKIP 对应语言）

| 组件 | 版本建议 | 用途 | 安装提示 |
|------|----------|------|----------|
| **Node.js** | 20+ | TS 测试与 `aggregate.ts` | https://nodejs.org/ |
| **.NET SDK** | 10+（目标框架 `net10.0`） | C# 测试 | https://dotnet.microsoft.com/download |
| **Lua** | 5.4 / 5.5 | Lua 测试（`lua` target，string.pack） | Windows 常见可执行文件为 `lua55.exe` |
| **LuaJIT 2.1** | 经 `lupa` 提供 | `lua51` target 的真机验证（客户端 tolua 同款） | `python -m pip install lupa`，走 `lupa.luajit21` |

### 2.3 环境变量

| 变量 | 作用 |
|------|------|
| `BENCH_ITERS` | 性能测试迭代次数（默认 **50000**）；四语言应设相同值以便对比 |
| `SKIP_BUILD=1` | （shell）跳过 `rebar3 escriptize` |
| `SKIP_GEN=1` | （shell）跳过 `genProto` 重新生成 |
| PowerShell | `-SkipBuild` / `-SkipGen` / `-SkipBench` 同上 |

### 2.4 PATH 说明

- `run_all.ps1` 启动时会 **重新加载** 系统 PATH，避免 IDE 未重启读不到新装的 `dotnet` / `lua55`。
- Lua 脚本会自动识别 `lua`、`lua55`、`lua54` 等命令名。

---

## 3. 一键执行流程

```
┌─────────────────────────────────────────────────────────────┐
│  run_all.ps1 / run_all.sh                                   │
├─────────────────────────────────────────────────────────────┤
│  ① rebar3 escriptize          构建 genProto                 │
│  ② genProto proto …           生成 erl/ts/cs/lua 代码       │
├─────────────────────────────────────────────────────────────┤
│  正确性（Correctness）                                      │
│  ③ Erlang codec_test          round-trip + 导出 vectors     │
│  ④ Erlang protoTest           48 条类型矩阵 + 导出 allType  │
│  ⑤ TS / CS / Lua codec_test   round-trip + 解码 Erlang 向量 │
│  ⑥ TS / CS / Lua protoTest    各语言 48/49 条类型矩阵       │
│  ⑥a check_lua_targets         lua 与 lua51 只差 ByteArray   │
│  ⑥b compare_bytearray_runtimes 两份 ByteArray 逐字节对照    │
│  ⑥c LuaJIT codec_test         生成代码真跑在 LuaJIT 2.1 上  │
│  ⑦ compare_proto_vectors      四语言 allType 字节逐字节比对 │
│  ⑧ 各语言 protoTest --cross  解对方字节 -> dump 数据        │
│  ⑨ compare_xdecode           4x4 组合逐字段比对解出的数据   │
│  ⑩ Erlang verify_cross        解码各语言 cross_*.json       │
├─────────────────────────────────────────────────────────────┤
│  性能（Benchmark，可用 -SkipBench 跳过）                    │
│  ⑪ 各语言 bench_heavy         写 bench/results/<lang>.json  │
│  ⑫ node bench/aggregate.ts    控制台表格 + bench_report.md  │
└─────────────────────────────────────────────────────────────┘
```

### Windows

```powershell
cd test
.\run_all.ps1
```

常用变体：

```powershell
.\run_all.ps1 -SkipBuild -SkipGen    # 只跑测试，不编译/生成
.\run_all.ps1 -SkipBench             # 只跑正确性
$env:BENCH_ITERS = "100000"
.\run_all.ps1                        # 加长性能测试
```

### Linux / macOS

```bash
cd test
chmod +x run_all.sh
./run_all.sh
SKIP_BENCH=1 ./run_all.sh
BENCH_ITERS=100000 ./run_all.sh
```

---

## 4. 正确性测试

### 4.1 测什么

1. **跨语言共用向量**（`codec_test`）：6 条消息的 round-trip（`phoneNumber` / `tbinary` /
   `tbytes` / `tmap` / `toneof` ×2），外加 Erlang 导出 `vectors/codec_vectors.json`、
   TS/CS/Lua 反向导出 `vectors/cross_<lang>_*.json`。
2. **各语言类型矩阵**（`protoTest`）：48 条（C# 49 条，多一条 null 对齐）覆盖
   每种宽度的 min/max、空容器、binary/map/oneof、嵌套与同类型多列表，以及
   `allType` 的 56 个字段（全默认 / 全最小 / 全最大 / 只改浮点）。
3. **四语言字节一致性**（`compare_proto_vectors.ts`）：各语言 `protoTest` 把
   `allType` 的四条用例编码成 hex 写进 `vectors/proto_<lang>.json`，这里逐字节比对。
4. **跨语言解码**（`compare_xdecode.ts`）：每种语言用 `protoTest --cross` 读四种
   语言编出的字节，逐个解码、再把解出来的数据 dump 成 JSON 写进
   `vectors/xdecode_<lang>.json`；最后 4 x 4 = 16 个组合（4 个解码器 x 4 份源字节）
   逐字段对照，必须完全一致。

第 3、4 条都不能省，它们回答的是两个不同的问题：

| 检查 | 回答的问题 | 漏掉会怎样 |
|------|------------|------------|
| 字节比对 | 同一份数据，四语言编出的字节是否一样 | 各写各的编码，线上互相读不了 |
| 跨语言解码 | A 写的字节，B 解出来的数据是否与 A 一致 | 字节一样但解码器理解不同，两端显示不同的值 |

带 tag 的 `integer` / `number` 最容易各写各的——C# 曾经直接把 `integer` 写成定宽
int64、`number` 写成定宽 double，自测完全正常，跟其它三语言对不上，正是字节比对
抓出来的。

跨语言解码这一层里，每个语言的 `--cross` 还多做一条断言：**解完再编回去必须一字
不差**。它能拦住「解码器漏读某个字段、编码器也刚好不写它」这类互补 bug——那种
bug 下字节比对和 round-trip 都是过的。

### 4.1.1 dump 格式为什么不用裸 JSON number

`xdecode_<lang>.json` 里所有值都带类型前缀，没有任何裸 number：

| 类型 | 形式 | 原因 |
|------|------|------|
| 整数 | `"i:123"` | JS 的 `number` 只有 2^53，`uint64` 会静默失真 |
| 浮点 | `"d:3ff8000000000000"` | double 位模式；各语言浮点格式化不同（`1e+300` / `1.0e300` / `1E300`） |
| 字符串 | `"s:..."` | 与上面两类区分开，避免 `"123"` 到底是串还是数 |
| 布尔 / 未设置 | `true` / `false` / `null` | JSON 原生类型，无歧义 |

浮点还刻意按「数学值」判而不是按运行时类型：`0.0` 在 Erlang 里是 float、在 TS/C#
里只是个 `0`，按类型判会让同一份数据在两种语言里 dump 成不同形状。所以规则是
「整数值且落在 2^53 内 -> 写成 `i:` 形式」，四个语言一致。

### 4.1.2 用例里为什么要按语言区分极值

`allType` 的四条用例要在四个语言之间字节一致，所以取值限定在共同可表达的范围：

| 类型 | 上限来源 | 用例取值 |
|------|----------|----------|
| `int64` / `uint64` 定宽 | Lua 整数是有符号 64 位 | `±2^63-1`（`uint64` 上半段不可用） |
| `integer` / `number` | TS / C# 的 `number` 只有 2^53 | `±9007199254740991` |

真正的 `int64` / `uint64` 极值由各语言的专项用例覆盖（`tint64_minmax`、
`tuint64_minmax`、`tinteger_zigzag`），那些用例不参与跨语言比对。

### 4.1.3 `bytes` 为什么要单独开用例

`bytes` 与 `string` / `binary` 的线格式**只差长度前缀位宽**（32 位 vs 16 位），其余语义完全一样。
正因为「几乎一样」，它最容易在实现里被顺手当成 `binary` 处理：编码侧 >64KB 会直接抛
`binary_too_long`（fail fast，还算好发现），解码侧若按 16 位读长度，就会把后面所有字段
整体读错位——那才是静默的灾难。所以它不塞进 `allType`，而是单独用 `tbytes`（协议号 60）验证：

| 用例 | 载荷 | 在哪 | 验证什么 |
|------|------|------|----------|
| `tbytes_basic` | `data` 3 字节；`chunks` 两个元素（2 字节 + 1 字节） | `codec_test`，进 `codec_vectors.json` | 四语言编出的字节逐字节相同；TS/C#/Lua 解 Erlang 的 hex 后再编回去一字不差 |
| `bytes>65535` | `data` 与 `chunks[0]` 都是 **70000 字节** | 各语言 `codec_test` 本地，**不进 vectors** | 32 位前缀真的生效：若退化成 16 位，编码会抛 `too_long`、解码会把长度读成低 16 位 |
| `tbytesmap_basic`（协议号 61） | `map<string,bytes>` 1 项 + `oneof` 选 `blob` 分支 | `codec_test`，进 `codec_vectors.json` | **map 的 value 与 oneof 分支**里的 bytes——这两条代码路径（`encodeValue/decodeValue`、`buildOneofEncode/Decode`）跟单字段 / list 不是同一段，没有用例就等于从没执行过 |
| `bytesmap_multi` | 同一 map **3 项**（含空 value）+ oneof 三种形态（blob / num / 未设置） | 各语言 `codec_test` 本地，**不进 vectors** | 多元素 map 与 oneof 的 tag 派发；不进向量是因遍历顺序各语言不同（见下） |

为什么不把 70000 字节那条也放进共用向量：hex 是明文的 2 倍（140KB 一条），
既撑大 `vectors/*.json` 又拖慢四语言比对，而它要证明的事情（前缀位宽）本地一条断言就够。

> 「既然只是位宽不同，为什么不把 `binary` 直接改成 32 位、省掉 `bytes`」——
> 因为存量数据的 `binary` 长度前缀是 2 字节，改宽度会让老包**静默错位**而不报错。
> 完整权衡见 [README 的「为什么不直接把 binary 改成 32 位」](../README.md#为什么不直接把-binary-改成-32-位省掉-bytes)。

为什么多元素 map 不进共用向量：**map 的遍历顺序各语言不同**——Erlang 按 term order，
其他语言按插入序。多元素 map 编出的字节顺序不一样，做不了跨语言逐字节比对。
现有 `tmap_full` 的三个 map 都只用 1 项，也是这个原因。所以「多元素」只做本地 round-trip。

`tbytes` 的字段布局也顺带钉住两件事：单字段 `bytes` 与 `list[bytes]` 行为一致、但生成器里
是两条独立分支（列表长度的 16 位与元素长度的 32 位是两个独立的量，别合并），以及空元素
（`chunks` 里的 0 字节项）必须解成空字节串而不是 `nil`/`null`。

Erlang 侧另有一条内存行为约定：`bytes` 字段虽有自己的独立解码分支，但「共享切片 /
`binary:copy`」的判定规则与阈值跟 `string` 一致（`?BinaryShareSize` = 65、
`?BinaryCopyRatio` = 1.2）。要复核时用
`binary:referenced_byte_size/1` 看解出来的字段是不是还引用着整个包体即可。

两个 Lua target 的 `write_bytes` / `read_bytes` 是**各写一份**的独立实现（5.3 用 `>s4`，
5.1 用 `wu32` + `ru32`），所以 `tools/bytearray_vectors.lua` 里单独加了 `bytes_empty` /
`bytes_abc` / `bytes_utf8` 三条做双运行时字节对照（现共 75 条）。
`binary` 不用加——它是 `string` 的别名，已随 `str_*` 覆盖。70000 字节那条同样不 emit hex，
只在两个运行时各 round-trip 一遍确认自洽。

### 4.2 线格式

| 语言 | 网络包 | 互通向量 |
|------|--------|----------|
| Erlang / Lua | `<<MsgId:16/big, Body>>` | `codec_vectors.json` 仅 **Body** hex |
| TS / C# | 仅 **Body** | 同上 |

### 4.3 扩展用例

编辑 `test/erl/codec_test.erl` 的 `erl_cases/0`，再跑 `run_all` 即可刷新向量并驱动各语言。
四种语言的 `codec_test` 里各有一段按 msgId 分派的 `decode_body` / `encode_body`，
新增消息时四份都要一起补，否则那边的 `default` 分支会直接抛「unsupported msgId」。

载荷很大（几十 KB）的用例**不要**放进 `erl_cases/0`：它会被导成 hex 写进
`codec_vectors.json`，既撑大向量又拖慢四语言比对。参照 `bytes_over16/0`，
在各语言脚本里单独做一次本地 round-trip + 长度断言即可（不进向量）。

### 4.4 两个 Lua target：`lua`（5.3+）与 `lua51`（5.1 / LuaJIT 2.1）

客户端 tolua.dll 的语言基线是 **Lua 5.1 + LuaJIT 2.1**（有 `lua_objlen` 没有
`lua_rawlen`，有 `bit`/`ffi` 没有 `string.pack` / `math.type` / `lua_isinteger`），
所以 Lua 有两个生成目标：

| target | ByteArray 实现 | 运行时 |
|--------|----------------|--------|
| `lua <dir>` | `string.pack` / `string.unpack` | Lua 5.3+ |
| `lua51 <dir>` | `bit` 拆字节 + `ffi` 搬浮点 | Lua 5.1 / LuaJIT 2.1 |

两者的差别**只在 `ByteArray.lua`**：`pb*.lua` 只调 `byteArray.write_uint8` 这类方法名，
两种实现的方法名和字节语义完全一致，所以两个 target 生成的 `pb*.lua` 逐字节相同。
这一条由 `check_lua_targets.py` 钉死（只比生成物，手写的 `codec_test.lua` 不比）。

`compare_bytearray_runtimes.py` 把 `tools/bytearray_vectors.lua` 在两个真实运行时各跑一遍：
lua5.5 跑 `test/lua` 的 string.pack 版、LuaJIT 2.1 跑 `test/lua51` 的 bit+ffi 版，
输出必须逐行一致。它同时校验生成标记（`target=lua53 impl=pack` vs
`target=lua51 impl=luajit`），并反向验证 lua51 的 `ByteArray.lua` 在 5.3 上会加载失败
（没有 `bit`）——说明确实跑了两份不同的实现，不是同一个文件跑了两遍。

里面有几条用例是专门钉「两个 target 曾经分叉过」的边界，别再删：

- `bool_zero_int` / `bool_one_int` / `bool_list_int01` —— Lua 里 `0` 是真值，
  `value and 1 or 0` 会把 `0` 写成 `01`；只有把 `0`/`1` 当 bool 传才测得出来，
  `true`/`false` 覆盖不到这条路径。
- `str_number` —— `string.pack` 的 `s2` 走 `luaL_checklstring`，number 会自动转字符串。
- `i64_2p63` —— 必须两侧同时抛错。LuaJIT 里 `9223372036854775807` 这个字面量
  就等于 `2^63`，写成 `<= 9223372036854775807` 等于放它进来、静默写成 `-2^63`。

取值上有意避开两类「本来就不可比」的值：

- 64 位上限只到 2^53（LuaJIT 只有 double，更大的值表示不了）；
- `number` 不塞「浮点但值为整数」的 5.0（5.3 的 `math.type` 判 float、5.1 分不出来）。

这两类值只在各语言自己的 `protoTest` 里测。

---

## 5. 性能测试

### 5.1 负载说明

按场景分类（`proto/3_bench.mpdf`）：

| 场景 | 消息 | msgId | 说明 |
|------|------|------:|------|
| scalar | `tBenchScalar` | 3002 | 密集标量（int32/64、string、binary、bool/float） |
| list | `tBenchList` | 3003 | 大 list（int32 / string / binary / record） |
| map | `tBenchMap` | 3004 | 多类型 map |
| oneof | `tBenchOneof` | 3005 | 多个 oneof |
| nested | `tBenchNested` | 3006 | 嵌套 record + list |
| heavy | `tBenchHeavy` | 3007 | 综合混合（原单场景） |

gpb 对照协议：`test/gpb/proto/bench_heavy.proto`（逻辑负载对齐，线格式不同）。

### 5.2 度量方式

每种语言对每个场景：

1. 预热 200 次
2. 计时 **N 次纯编码**（`BENCH_ITERS`，默认 50000）
3. 计时 **N 次纯解码**
4. 记录 **`body_bytes`**（编码后包体字节数，便于与 gpb 做体积对比）

结果写入 `bench/results/<language>.json`（含 `cases[]` 数组）。

### 5.3 对比表

`bench/aggregate.ts` 读取所有结果，生成：

- 控制台表格（按场景分组）
- `bench/bench_report.md`：包体大小对比表 + 各场景性能表（含相对 Erlang 倍率）
- `bench/bench_summary.json`

### 5.4 如何解读结果

- 数字是 **本机、当前生成代码、当前运行时** 的相对比较，不是行业标准 benchmark。
- 应用 **相同 `BENCH_ITERS`、Release 构建（C#）、多跑几次** 减少噪声。
- **body_bytes**：genProto 与 gpb 线格式不同，只比体积趋势，不要做字节级等价断言。
- 主要用途：对比 genProto 各语言后端，以及与 gpb（Protobuf）的相对开销。

### 5.5 gpb（Protobuf）对比

`test/gpb/` 目录包含 [gpb](https://github.com/tomas-abrahamsson/gpb) 上游 clone（`vendor/`，首次 `compile.ps1` 自动拉取）及与 bench 场景等价的 **`bench_heavy.proto`**。

| 项 | genProto Erlang | gpb |
|----|-----------------|-----|
| 线格式 | 自定义（定长 int + 16-bit len string 等） | Google Protobuf |
| 结果文件 | `bench/results/erl.json` | `bench/results/gpb.json` |
| 负载 | `bench_heavy.erl` sample | `bench_heavy_gpb.erl` 同结构 sample |

`run_all` 在 Erlang bench 之后自动跑 gpb bench 并写入汇总报告。详见 `test/gpb/README.md`。

---

## 6. 为什么 C# 明显慢于 Erlang / TypeScript？

这是 **当前生成代码形态** 导致的，并不表示 .NET 只能这么慢。主要原因：

### 6.1 每次编码都重新分配缓冲区

C# 生成的 `Serialize()` 典型模式：

```csharp
using var memoryStream = new MemoryStream();
using var binaryWriter = new EndianBinaryWriter(...);
Serialize(binaryWriter);
return memoryStream.ToArray();  // 新 byte[] 每次分配
```

性能脚本在循环里 **每次迭代** 都调用 `Serialize()`，因此每轮都有 `MemoryStream` 扩容 + `ToArray()` 拷贝。  
Erlang 的 `encodeIol/encodeBin` 直接拼 **iolist / binary**，BEAM 对二进制分配高度优化，热路径更短。

### 6.2 解码大量堆分配

C# 解码 `tBenchHeavy` 时，每个 map 字段都会 `new Dictionary<...>()`，每个 list `new List<...>()`，每个嵌套 record `new benchLeaf()` 等。  
**每次 decode 都是一整棵新对象树**；Erlang 解码同样会建 term，但 record/map 在 BEAM 上分配成本更低，且无 GC 停顿模式与 generational GC 不同。

### 6.3 抽象层与动态分发

- `ProtocolCore.WriteValue<T>` / `ReadValue<T>` 含 **类型 switch**；oneof 使用 `(byte tag, object value)?`，分支上可能有 **装箱**。
- 使用 MiscUtil 的 `EndianBinaryWriter/Reader`，比 TS 里内联的 `ByteArray.write_int32`、Erlang 宏展开多一层间接调用。

### 6.4 字符串与集合

- .NET 字符串为 **UTF-16**；编解码时与 UTF-8 线格式转换有额外成本。
- `Dictionary` 迭代 + 多次 `WriteValue` 调用；Erlang 侧 map/list  comprehension 直接产出 iolist 片段。

### 6.5 测试方式对 C# 更“严”

当前 bench **刻意复用同一套 API**（公开 `Serialize()`/`Deserialize()`），包含上述所有分配，  
**没有** 复用 `MemoryStream`、没有 object pool、没有 `ArrayBuffer` 零拷贝——若优化生成器或 bench 写法，C# 数字会显著改善。

### 6.6 为何 Erlang 往往最快

- genProto **最初为 Erlang 网络场景优化**，encode 产出 iolist，decode 手写 bit syntax，路径最短。
- 本次 bench 的样本构建、计时也在 Erlang 进程内，无 FFI。
- OTP 对 binary 有 sub-binary 等优化，适合协议编解码类 workload。

### 6.7 TypeScript 介于两者之间

Node 单线程 + V8 对短循环 JIT 较好；`ByteArray` 在数组上就地写入，比 C# 每轮 `MemoryStream` 轻。  
解码仍要分配 JS 对象，故 decode 通常慢于 encode，且一般不如 Erlang decode。

---

## 7. 单独运行命令

### 正确性

```powershell
# 跨语言共用向量（6 条 round-trip，含 tbytes；另跑一条 70000 字节的 bytes 本地用例）
cd test/erl
erlc -I . codec_test.erl protoMsg.erl
erl -noshell -pa . -eval "codec_test:run(), init:stop()."

# 全量边界用例（48 条：各宽度 min/max、空容器、allType 56 字段矩阵）
erlc -I . protoTest.erl
erl -noshell -pa . -eval "protoTest:run(), init:stop()."

cd test/ts
node --experimental-strip-types codec_test.ts

cd test/cs
dotnet run --project CodecTest.csproj -c Release

cd test/lua
lua55 codec_test.lua

# Lua 5.1 / LuaJIT：两个 target 的产物关系 + 两份 ByteArray 的字节对照
python test/check_lua_targets.py
python test/compare_bytearray_runtimes.py

# 生成代码真跑在 LuaJIT 2.1 上（工作目录决定用哪个 ByteArray.lua）
cd test/lua51
python ../run_luajit.py . ../lua/codec_test.lua
```

### 性能

```powershell
cd test/erl
erlc -I . bench_heavy.erl protoMsg.erl
erl -noshell -pa . -eval "bench_heavy:run(), init:stop()."

cd test/ts
node --experimental-strip-types bench_heavy.ts

cd test/cs
dotnet run --project BenchHeavy.csproj -c Release

cd test/lua
lua55 bench_heavy.lua

cd test/bench
node --experimental-strip-types aggregate.ts
```

---

## 8. 常见问题

| 现象 | 处理 |
|------|------|
| 找不到 `dotnet` / `lua55` | 安装后重启终端；或直接跑 `run_all.ps1`（会刷新 PATH） |
| C# 只跑了 bench、没跑 CodecTest | 确认 `CodecTest.csproj` 已排除 `BenchHeavy.cs` |
| `bench_report.md` 缺某语言 | 对应 runtime 未安装被 SKIP；或该语言 bench 失败 |
| Erlang bench 写 JSON 失败 | 确认 `test/bench/results/` 存在（脚本会自动创建） |
| 性能波动大 | 增大 `BENCH_ITERS`；关闭其它占 CPU 程序；C# 用 `-c Release` |

---

## 9. 后续可优化方向（非测试范围）

若希望 **C# 性能接近 TS/Erlang**，需要在 **代码生成器** 侧改进，例如：

- 提供 `Serialize(Span<byte>)` / 复用 buffer 的 API
- 解码使用 struct/预分配池（视场景而定）
- 减少 oneof 的 `object` 装箱
- 可选 Source Generator 静态 dispatch

这些属于生成器增强，当前测试 intentionally 反映「开箱即用 API」的性能。
