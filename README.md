genProto
=====

    用于根据自定义的协议文件生成 erl, c#, lua的序列化和反序列化代码

Build
-----

    rebar3 escriptize  

Use
-----

    rebar3 escriptize生成的genProto genPtoto.cmd 在_build/default/bin下面 将其复制到可以被搜索的执行路径或者工作目录
    genProto ProtoInputDir Lang("erl", "lua", "lua51", "cs", "ts") OutDir(erl 存在两个输出目录 头文件和Erl文件的输出目录 其它语言只有一个输入目录)
    eg: genProto:convertDir(["./proto", "erl", "./test/erl/", "./test/erl/", "lua", "./test/lua/", "cs", "./test/cs/"]).

# 简单描述

    可用于erlang游戏或者erlang其他网络应用的协议解析编码解码的项目,具有较高的编码解码性能，
    协议文件存放在proto目录 文件名为 Message protocol definition file的缩写 mpdf。

# 支持的数据类型

    erl: int8 uint8 int16 uint16 int32 uint32 int64 uint64 integer number(整数或者浮点数) string binary bytes float(32位浮点数) double(64位浮点数) bool record(struct) list map oneof 以及上面类型的列表
    lua: int8 uint8 int16 uint16 int32 uint32 int64 uint64 integer number(整数或者浮点数) string binary bytes float(32位浮点数) double(64位浮点数) bool record list map oneof 以及上面类型的列表
    c#: int8 uint8 int16 uint16 int32 uint32 int64 uint64 string binary bytes float(32位浮点数) double(64位浮点数) bool record list map oneof 以及上面类型的列表
    ts: 同 erl/lua（含 integer/number/binary/bytes/map/oneof）

### binary 与 bytes 的区别

两者线格式完全一样——**长度前缀 + 原始字节**，只有长度前缀的位宽不同：

| 类型 | 长度前缀 | 上限 | Erlang | Lua | C# | TS |
|------|----------|------|--------|-----|----|----|
| `string` | 16 位 | 65535 字节 | `string()` | `"..."` | `string` | `string` |
| `binary` | 16 位 | 65535 字节 | `binary()` | 字符串 | `byte[]` | `Uint8Array` |
| `bytes` | 32 位 | 4294967295 字节 | `binary()` | 字符串 | `byte[]` | `Uint8Array` |

超过 65535 字节的裸数据（例如「老格式 body」）必须用 `bytes`：`string` / `binary` 在编码时会直接抛错
（`string_too_long` / `binary_too_long`），Lua 侧也会 `error`。

**实现约定：`bytes` 走独立分支，`string` / `binary` 的生成结果一字不动。**
新增类型时不为「复用」去抽取、改写老类型的生成路径——Erlang 里 `string` / `binary` / `bytes`
是三个独立的解码分支、`deStringList` / `deBytesList` 是两个独立函数；Lua 两个 target 各写一份
`read_bytes` / `write_bytes`（`binary` 仍是 `string` 的别名）；TS / C# 同理各加一个独立方法。
宁可重复，也不让老类型的生成物因为新增类型而产生任何 diff。

行为必须对齐：`bytes` 沿用与 `binary` 相同的空值处理、`oneof` / `map` 分支和解码期内存策略。所以：

- 解码 `bytes` 与解码 `string` 的**判定规则与阈值完全一致**（代码各一份）：长度 < `?BinaryShareSize`(65) 直接共享切片；
  否则按「引用大小 / 字段长度 > `?BinaryCopyRatio`(1.2)」决定是否 `binary:copy/1`，
  避免一个 100 字节的小字段把整个几十 KB 的包体吊在内存里（两个阈值宏定义在生成物
  `protoMsg.erl` 头部，可按下发包体的大小特征调）。
- `list[bytes]` 是「16 位列表长度 + 每个元素各自的 32 位长度前缀」，即列表本身最多 65535 个元素，
  但**单个元素**可以超过 65535 字节。

#### 为什么不直接把 `binary` 改成 32 位、省掉 `bytes`？

既然只差长度前缀位宽，把 `binary` 直接放宽到 32 位、删掉 `bytes` 看起来更干净，但**不能这么做**：

- **会破坏存量数据**。老的 `binary` 字段前面是 2 字节长度，解码端若按 4 字节读，会把「内容的前 2 字节」
  一并算进长度低位，**不抛异常，而是整帧后续字段全部错位**——线上表现是「某些包解出垃圾数据」，
  比直接报错难排查得多。`string` 同理必须保持 16 位。
- **方案 B 反而要改动老类型的生成物**。`bytes` 现在的成本就是四语言各多一组独立分支，
  老类型一行没动；而把 `binary` 改成 32 位，得动 `binary` 的解码分支、拆开 Lua 里
  `binary = string` 的别名、改 C# `List<byte[]>` 的专属重载——这些全是老代码。
  用「改老代码」换「删新代码」不划算，何况还要付 breaking 的代价。
- **小 blob 会变胖**。字段多、每个都很小的场景（`benchLeaf` 的 `p1..p4`、`map<string,binary>` 的 value）
  十几个字节的载荷多 2 字节就是 +15% 以上。
- **破坏 `map<string,binary>` 的对称性**。现在 key / value 前缀同为 16 位；改完变成 16 / 32，
  同一个 map 里出现两种宽度，是最容易写错、又最难从生成代码上看出来的地方。

所以 `bytes` 不是 `binary` 的重复品，它是**在完全不动存量格式的前提下拿到 32 位长度前缀**的唯一手段。
真要统一位宽，只能 `string` / `binary` / `bytes` 全线 32 位一起改（且必须接受 breaking），
那是一次需要配协议版本号的独立迁移，不该顺手做。

#### 各语言读写入口

| 语言 | 写 | 读 |
|------|----|----|
| Erlang | `?bytes(V)` / `?list_bytes(L)`（`encodeIol/2` 内部调用） | `decodeBin/2` 自动切 `<<Len:32/big, Bin:Len/binary>>` |
| Lua | `byteArray.write_bytes(s)` | `byteArray.read_bytes()` |
| C# | `binaryWriter.WriteBytes(byte[])` | `binaryReader.ReadBytes()` |
| TS | `byteArray.write_bytes(u8)` | `byteArray.read_bytes()` |

```mpdf
sessionBody {
    bytes body;             // 单块裸数据，32 位长度前缀
    list[bytes] chunks;     // 每片各自 32 位前缀
}
```

`bytes` 只负责「怎么装字节」；字节本身怎么解释（protobuf / json / 自定义结构）由业务层决定。
各语言拿到的字段类型见上表（Lua 是字符串、C#/TS 是 `byte[]` / `Uint8Array`）。

跨语言一致性由 `test/` 里的 `tbytes` 用例钉住（含 70000 字节这种 16 位前缀装不下的场景），
见 **[test/TESTING.md](test/TESTING.md)**。

# 协议命名约定

协议文件（`.mpdf`）里要区分 **类型关键字** 和 **字段名**：

- **类型关键字**（写在字段类型位置）是 mpdf 语法的一部分，例如 `bool`、`int32`、`integer`、`number`、`float`、`double`、`string`、`list[...]`、`map<...>`、`oneof`，应当继续使用。
- **字段名**（写在类型后面的标识符）会原样生成到 Erlang record、C# 属性、TS/Lua 表字段等，**不要**使用各目标语言的保留字或与类型同名的单词。

### 禁止或应避免的字段名示例

| 类别 | 示例（不要用作字段名） |
|------|------------------------|
| C# / 多语言 | `bool`, `int`, `float`, `double`, `string`, `byte`, `long`, `short`, `object`, `void` |
| 与标量类型同名 | `int8`, `int16`, `int32`, `int64`, `uint8`, `uint16`, `uint32`, `uint64` |
| 与消息/类型同名 | 字段名 `union`（消息类型可叫 `union`，字段建议用 `uval` 等） |

### 推荐写法

```mpdf
tbool {
    bool flag;        // 好：类型 bool，字段 flag
}

allType {
    bool flag;
    int32 v32;
    float f32;
    double f64;
    union uval;       // 好：消息类型 union，字段 uval
}
```

```mpdf
// 不好：字段名与类型/语言关键字冲突
tbool { bool bool; }
allType { int32 int32; float float; union union; }
```

说明：

- 字段改名 **不改变线格式**（只影响各语言源码里的标识符，不影响二进制布局）。
- C# 生成器对少量保留字仍有 `@field` 兜底，但协议侧应优先遵守上述约定，避免依赖转义。
- 测试协议 `proto/0_test.mpdf` 已按此约定维护；新增消息请参照执行。

# 模块划分与 id 账本（proto/msgId.lock）

    协议文件名格式：<模块索引>_<模块名>.mpdf，例如 0_test.mpdf、2_combo.mpdf
    模块索引只用于区分模块和生成 Handler 名，**不再决定协议号、也不决定错误码号**。

## 为什么不用「模块索引 * 段大小」现算

    那样每模块要预留一段：预留小了，协议多的模块放不下（得拆文件）；预留大了，id 很快
    顶出包头 16bit（65535）之外。而且现算意味着加一个协议就把后面所有 id 推移，
    客户端立刻对不上。

## 账本文件：两个 Erlang term，各自按模块分段

    proto/msgId.lock 是个 term 文件，里面两个列表：先协议，后错误码。
    每个列表内部再按模块分段，段首是 `%% @module 模块文件名`（<模块索引>_<模块名>）。

        %% ------------------------------ 协议 ------------------------------
        [
            %% @module 0_test

            {<<"test">>, 1},
            {<<"phoneNumber">>, 2},
            ...
            %% @module 2_combo

            {<<"comboLeaf">>, 41},
            ...
        ].

        %% ----------------------------- 错误码 -----------------------------
        [
            %% @module 0_test

            {<<"ERR1">>, 1},
            ...
        ].

    直接读，不需要 genProto 参与：

        {ok, [MsgIdList, ErrCodeList]} = file:consult("proto/msgId.lock").

    段只是注释，不影响 consult；分段的目的是**减少并行开发的 git 冲突**：

      * 给某个模块加协议 -> 只会改「那个模块那一段」的末尾几行，别人的段原样不动；
      * 段与段之间不共享行（每段单独一条 `%% @module` 头 + 自己的条目），
        两个人分别改 2_combo 和 3_bench 时不会撞在同一个 hunk 上；
      * 段按模块索引排序（0_test、1_error、2_combo...），段内按 id 升序，
        所以文件顺序固定，不会因为谁先提交而抖。
      * 每条 `%% @module` 段头后面空一行，段界一眼能看出来；空行只是排版，
        `file:consult` 直接忽略。

    **段归属不进 term，也不从账本里读回来**：每次写出时按本次构建的文件名现算
    （协议名 -> 模块，生成 handler 名用的就是同一张表）。这样把协议从 2_combo 搬到
    3_bench，账本里不会留下过期的模块名，也不存在"要记得改第三个字段"这回事。

    代价：账本里有、但本次构建里没出现的条目（写回时标 %% unused），反查不到模块，
    会集中落到 `(unknown)` 段，id 仍然占着。临时注释掉一个协议再放回来，会多出两次
    搬移的 diff，仅此而已。

## 分配规则（协议 / 错误码同一套）

    1. 账本里有这个名字 -> 永远用账本里的 id。
    2. 账本里没有这个名字 -> 取「当前最大 id + 1」，并写回账本。
    3. 本次构建里没出现这个名字 -> 条目保留、行尾标 %% unused，id 不回收
       （否则老客户端会把新协议当成老协议解析）。
    4. 账本不存在（首次 / 手删）-> 按「模块索引升序 + 模块内声明顺序」从 1 紧凑编号，
       协议和错误码各自从 1 开始，并立即落盘。所以删掉账本 = 重建，可重复。
       「模块索引」= 文件名下划线前的数字（`10_x.mpdf` 的 10），按**数字**比较而不是
       字符串：字符串序里 '0' < '_'，会把 10_x 排到 1_x 前面，错误码的发号顺序就反了。
    5. 校验：名字全局唯一、id 唯一且在 1..65535，任一不满足直接 halt(1)，不产出文件。

## id 与模块彻底解耦

    协议号只由账本决定，跟「协议写在哪个 .mpdf」「某个模块里放了多少个」都没有关系：
    把协议搬到别的文件、拆模块、合模块，id 都不动。所以也不存在「每模块预留一段」
    这类规则，更没有单模块数量上限。

    要保住线上已经发出去的 id，靠的不是命令行参数，而是把 proto/msgId.lock 提交进
    版本库——它就是 id 的唯一真源。账本万一被误删/误改，从 git 里 checkout 回来即可；
    只有拿不到账本时才会按模块顺序重新编号（破坏性变更，客户端服务端要一起发）。
    账本格式只认 term（`file:consult` 能读的两个列表），解析失败直接报错，不做兜底迁移。

## 16bit 上限

    协议号在包头占 2 字节（`<<MsgId:16/big, ...>>`、`write_uint16(message.msgId)`），
    硬上限 ?MaxMsgId = 65535；错误码同样是 1..65535。账本用尽时会报错并提示
    清理 unused 条目或改用 4 字节协议号。

## include/genDef.hrl

    只剩 ?MaxMsgId = 65535（协议号/错误码的 16bit 硬上限）。这里没有「每模块段大小」
    这类常量——id 不按段分配，也就不需要它。

# 注释生成（四种语言都有）

    .mpdf 里的注释会带进四种语言的产物，语义一致、写法各按目标语言的注释文法：
    1. 协议名上方、紧贴且中间没有空行的注释 -> 挂在该消息/结构体上
    2. 字段 ";" 后同一行的注释（// 或 %%）-> 挂在字段声明行尾
    3. oneof 的注释写在 "oneof x {" 行尾或 "}" 行尾均可，取其一挂在该 oneof 字段上
    4. 注释里的 $errcode[...] 只是错误码声明，不会出现在生成的注释文本里

各语言的落点：

    Erlang  protoMsg.hrl 里 -record 前一行写 "%% "，字段行尾 "%% " 从第 60 列开始对齐
    C#      class 前写 "/// <summary>" 文档注释（& < > 已转义），字段行尾 "// "
    TS      class 前写 JSDoc "/** */" 块，字段行尾 "// "
    Lua     构造函数前逐行 "-- "，字段行尾 "-- "

    C#/TS/Lua 的字段注释不是固定列，而是按「本类里带注释的最长那行 + 2 列」对齐，
    字段名长短不一时也不会出现注释挤在一起或飘很远。

    oneof 在 C#/TS/Lua 里被压成一个 `(tag, value)` 字段，光看名字看不出 tag 含义，
    所以注释后面自动补一段分支映射：`[1=gold, 2=coupon, 3=voucher]`。

```mpdf
%% 人物信息
person {
    string name;   // 名字
    int32  id;     // 唯一 id
}
```

```erlang
%% 人物信息
-record(person, {
	name = "" :: string()                                     %% 名字
	, id = 0 :: int32()                                       %% 唯一 id
}).
```

```csharp
	/// <summary>
	/// 人物信息
	/// </summary>
	public class person : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<person>
	{
		public const int ProtoId = 1;
		public string name;  // 名字
		public int id;       // 唯一 id
```

```typescript
/**
 * 人物信息
 */
export class person {
	public static readonly PROTO_ID = 1;
	public msgId: number = 1;
		public name: string = "";  // 名字
		public id: number = 0;     // 唯一 id
```

```lua
-- 人物信息
local function person()
	return setmetatable({
		msgId = 1,
		name = "",  -- 名字
		id = 0,     -- 唯一 id
```

# Lua 模板与输出目录（`lua <dir>`）

    ByteArray.lua 不是生成的，是 src/writeLua/gLuaCode.lua 这份模板原样拷到输出目录；
    生成的 pb*.lua 里 encode/decode 全调 ByteArray，缺了它整批产物都是废的。

    模板是按候选路径找的（escript 在本仓库位于 yzyTools\genProto，不在仓库根，
    原来那套 repo_root() 往上推三层会落到 F:\ 上，永远找不到）：
        1. $GENPROTO_LUA_TEMPLATE（环境变量，显式指定）
        2. <escript目录>/genProtos/src/writeLua/gLuaCode.lua
        3. <escript目录>/../genProtos/src/writeLua/gLuaCode.lua
        4. <repo_root>/yzyTools/genProtos/src/writeLua/gLuaCode.lua
        5. <repo_root>/src/writeLua/gLuaCode.lua（上游布局）
    全都没有 -> 直接中止，把试过的路径全列出来。

    输出目录不存在会自动建（filelib:ensure_dir）；写文件失败也直接中止。
    以前是目录不存在时只打一行 "write to lua file error"，后面照样打印 succ.，
    看着成功、其实一个文件都没写。

    注意：`lua <dir>` 用的 ByteArray 是 Lua 5.3+ 的 string.pack，LuaJIT（语言基线
    Lua 5.1）没有 string.pack / math.type —— 给客户端（tolua.dll = LuaJIT 2.1）生成时
    用 `lua51 <dir>`，它只把 ByteArray.lua 换成 bit+ffi 版，pb*.lua 一字不差：

        genProto proto lua  ./lua        # Lua 5.3+  (string.pack)
        genProto proto lua51 ./lua51     # Lua 5.1 / LuaJIT 2.1 (bit + ffi)

    两个 target 的差别只在 ByteArray.lua 一个文件（模板 gLuaCode.lua / gLuaCode51.lua），
    因为 pb*.lua 只调 byteArray.write_uint8 这类方法名，两种实现的方法名和字节语义
    完全一致。ByteArray.lua 头部第一行之后的注释会写明运行时基线 + target：

        -- 运行时基线: Lua 5.1 / LuaJIT 2.1 (bit + ffi) | target=lua51

    运行时也能自报：`ByteArray().target` / `ByteArray().impl`（`pack` 或 `luajit`）。
    5.1 版没有 bit 就直接加载报错，不会静默降级。


# 生成物按模块拆文件（入口不变）

    协议一多，单文件会很夸张（线上协议实测 16 万行 / 3.2 MB / 3500 个全局名）。
    现在四种语言都按 mpdf 模块（文件名 <索引>_<名字>）拆成一模块一个文件，
    入口文件的路径和对外 API 不变，外部只加载/引用入口：

    Lua:
        protoMsg.lua            <- 入口：require 各模块，合并成 protoMsg 表
        pbTest.lua              <- 一个 mpdf 模块一个文件，返回本模块的构造函数/元表
        ...
        protoName.lua           <- id -> 消息名，量小，不拆

        入口会把消息注入 _G，老的 test() 调用照旧；新代码可以用 protoMsg.test()。
        子文件里每条消息是一个 do...end 块（Lua 单函数最多 200 个 local，
        3000 条消息只有靠作用域才能过）。

    C#:
        protoMsg.cs             <- 入口：namespace + ProtocolCore（接口/枚举/工具）
        pbTest.cs               <- 一个模块一个文件，同 namespace，using GenProto 不变

    TS:
        protoMsg.ts             <- 入口：ByteArray / ProtoMessage / ProtoName / MessageFactory
        pbTest.ts               <- 一个模块一个文件，导出消息类 + MESSAGES 注册表

        入口 import 各模块的 MESSAGES 合并成工厂，再 export * 出去，
        import { person } from "./protoMsg.ts" 不用改。跨模块的嵌套消息用
        "./pbTest.ts" 这种带后缀的相对导入（Node 的 strip-types 要求）。

    Erlang:
        protoMsg.erl            <- 入口：对外 API 不变，encodeIol/2、decodeBin/2 按名字/id 转发
        protoMsg.hrl            <- 唯一公共头：类型定义 + 错误码 + include 所有 pb*.hrl
        pbTest.erl / pbTest.hrl <- 一个模块一个文件（.hrl 只装本模块 record）
        pbCombo.erl / pbCombo.hrl
        ...

    命名规则（四种语言完全一致，由 genProto:pbModName/1 统一实现）：
        0_test -> pbTest、1_error -> pbError、common -> pbCommon
        去掉模块索引数字，按 _ 分词转小驼峰，统一加 pb 前缀。
        好处是 Erl 的模块名、Lua 的 require 名、TS 的 import 路径、C# 的文件名一个样，
        跨语言对照代码不用换算。改名后撞名的会报错（Erlang 侧 build 时检查）。

        头文件只有两层，没有 pbCommon.hrl 了：
            protoMsg.hrl   类型 + 错误码 + include 下面所有模块头（按依赖拓扑序）
            pbXxx.hrl      只装本模块的 record，不 include 任何东西

        每个 pbXxx.erl 的结构是固定的：
            -module(pbTest).
            -include("protoMsg.hrl").        %% 全量 record + 类型 + 错误码
            <编解码宏内联一份>                %% min8/max8、?int32(V)、?list_record(List)…
            <helperFuncs / 本模块 encode / decode>

        也就是说：宏不再靠公共头传播，而是每个 .erl 里直接铺一份，编译期少一层
        include 间接；record 则统一从 protoMsg.hrl 拿全量可见。

        热路径：标量 helper（listLen / integer / string / binary / de*List）在每个模块里
        各有一份，同模块内的嵌套 record 走本地 subEncode / decodeRec，跨模块才回落到
        protoMsg:subEncode/2。拆文件不会给同模块嵌套加跨模块调用。

        协议目录里如果有 common.mpdf，它就是个普通模块（生成 pbCommon.erl/.hrl），
        没有特殊处理，record 按依赖顺序进 protoMsg.hrl。
        record **跨模块**引用成环（a_mod 的协议有字段是 b_mod 的 record，b_mod 反过来
        也有）等价于 import 成环，生成期直接报错并打印环路径 —— 这种环通常说明两个
        模块该合并、或者该把公共结构抽成第三个模块。同一个 mpdf 内部的互引 / 自引用
        不受此限，见「跨模块引用」一节。

    注意：生成器不会删旧文件。改了模块名（比如 2_combo 改成 4_combo）之后，
    老目录里的 pbCombo.* 需要手动删掉，入口文件里已经没有它们了。

# 接入现有 C# 项目（拷贝清单）

    只拷 protoMsg.cs 是不够的，最少需要三类文件：

    1) 入口：protoMsg.cs
       namespace GenProto 下的 ProtocolCore（ISerialize / IDeserialize / BasicTypeEnum
       和一个统一的读写分发），所有消息类都实现它的接口。

    2) 消息类：pb<模块>.cs
       用哪个模块就拷哪个。跨模块引用的消息（A 的字段是 B 模块的 record），
       B 对应的 pb 文件也要一起拷，否则编译期缺类型。

    3) 字节序依赖：MiscUtil 那 6 个文件（生成代码里 using MiscUtil.Conversion / MiscUtil.IO）
       EndianBitConverter.cs / BigEndianBitConverter.cs / LittleEndianBitConverter.cs /
       Endianness.cs / EndianBinaryReader.cs / EndianBinaryWriter.cs
       六个是一个整体：基类里 new 了 Big 和 Little，少一个就 CS0246。
       目标项目里已经有 MiscUtil 的话不用重复拷。

    不用拷的：CodecTest.cs / BenchHeavy.cs / *.csproj / obj / bin
    —— 那些是 genProto 自己的测试工程，跟协议无关。

    用法（拷进去就能用，不用写别的配置）：
        using GenProto;
        var bytes = new phoneNumber { number = new test { aa = "hi" }, type = 100 }.Serialize();
        var msg = new phoneNumber();
        msg.Deserialize(bytes);

    兼容性（实测）：
        目标框架 netstandard2.0 / netstandard2.1 / net10.0 都能编译通过；
        语言版本必须 C# 9 以上（protoMsg.cs 用了 `is not` 模式匹配）。
        老项目（.NET Framework 4.6.1+）引用 netstandard2.0 的产物即可，
        csproj 里加 <LangVersion>9.0</LangVersion>。

# 跨模块引用（用别的 mpdf 里定义的协议，必须先 import）

    协议里可以直接写别的 mpdf 文件定义的 record，位置覆盖：

        字段本身      comHead head;
        list 元素     list[comHead] heads;
        map 的 value  map<string,comHead> idx;
        oneof 分支    oneof auth { string token; comHead fallback; }

    但依赖要显式声明 —— 文件顶部、第一个协议之前：

        import 0_common;      // 写 .mpdf 的完整文件名，不带扩展名，一行一个
        import 2_combo;

        loginReq {
            comHead head;
        }

    规则：

        * 只认完整文件名：import 0_test;（不写 test，也不写 0_test.mpdf）；
        * 不能 import 自己，import 的模块必须存在；
        * import 不传递：A import B、B import C 时 A 仍然不能直接用 C 的协议
          （同 protoc，改一处不会顺着传递链炸一片）；
        * import 成环、没 import 就用别家的协议、协议名压根不存在 —— 全部在生成期
          报错，并指出「文件:协议.字段」；不会再静默生成 #Undefined{} 到编译期才炸；
        * 同一个 mpdf 内部的互引 / 自引用是**合法的**，不报错（见下）。

    各语言的处理方式：

        Erlang  protoMsg.hrl 按依赖拓扑序 include 各模块头，每个 pbXxx.erl 只 include
                protoMsg.hrl。模块内的 record 也不照抄协议号序，而是按依赖拓扑序输出
                （record 没有前向引用，被引用的必须先定义）。嵌套编码同模块走本地
                subEncode，跨模块回落到 protoMsg:subEncode/2。
        C#      同一个 namespace GenProto，各模块一个文件，类之间直接互相 new，
                不需要 using。字段名撞 C# 关键字时自动加 @（如 comBase base;
                -> public comBase @base;），调用侧也写 msg.@base。
        TS      自动 import { comHead } from "./pbCom.ts"，入口再 export * 出去，
                所以外部统一 import from "./protoMsg.ts" 即可。
        Lua     生成期不做链接，编码时按全局名找 comHead()，由入口 protoMsg.lua
                加载所有模块后注入 _G。也就是说跨模块引用要求先 dofile("protoMsg.lua")，
                单独 require 某个 pbXxx.lua 会因为找不到别的模块的构造函数而报错。

    同一个 mpdf 内部的前向引用 / 自引用 / 互引：

        协议层不设限，写法按协议号顺序写就行，生成器负责让四门语言都能编过：

            treeNode {                      %% 自引用：树、链、菜单
                string name;
                list[treeNode] children;
            }
            aaMsg { bbMsg b; }              %% 互引：A↔B
            bbMsg { aaMsg a; }

        Erlang 侧做两件事：
          1) 模块内 record 按依赖拓扑序输出 —— 无环的前向引用靠排序就解决了；
          2) 排不干净的边只可能是环上的回边，这些字段的注解从 #X{} 退成 X_t()，
             并在模块 hrl 末尾补一行 -type X_t() :: #X{}.（-type 支持前向引用）。
             自引用不退：-record(a, {x :: #a{}}) 本身就是合法 Erlang。
        实测：自引用、双节点互引、三节点环（含 oneof 回边）四语言编解码往返一致，
        字节级稳定（C# 42B == TS/Erl 44B - 2B msgId）。注意环在数据上必须是有限的，
        编码是运行期递归，真的套成无限结构会栈溢出。

    唯一注意点：map 里的 key 顺序是各语言容器自身的顺序（Lua table 无序，
    Erlang/TS/C# 按插入序），所以同一份数据不同语言序列化出来的字节可能不同 ——
    做签名/哈希要按解码后的字段算，不要按原始字节算。

# 产物文件头部的内容指纹（不再写构建时间）

    每个生成的文件（protoMsg.hrl / protoMsg.erl / pb<模块>.erl / pb<模块>.hrl /
    protoMsg.cs / pb<模块>.cs /
    protoMsg.lua / pb<模块>.lua / protoName.lua / ByteArray.lua /
    protoMsg.ts / pb<模块>.ts）第一行都带一行注释，注释符按语言区分：

    %% genProto 自动生成, 请勿手动修改 | 内容指纹 c16aad28     <- Erlang
    // genProto 自动生成, 请勿手动修改 | 内容指纹 9dd256c9     <- C# / TS
    -- genProto 自动生成, 请勿手动修改 | 内容指纹 1c1c6324     <- Lua

    为什么不是时间：时间每次都不一样，协议一个字没改、只是重新点一次生成，也会让
    所有产物都产生 diff，git 里全是噪声，真正的改动反而看不出来。

    指纹 = 本文件内容（占位符原样）的 md5 前 8 位十六进制，是纯函数，所以：

      * 内容不变 -> 指纹不变 -> 文件字节完全一致 -> git 里零改动；
      * 改了某个 mpdf -> 只有真正依赖它的产物指纹才变（实测只改 0_test 的一个字段，
        27 个产物里只有 pbTest.erl / pbTest.hrl / protoMsg.erl / pbTest.cs /
        pbTest.ts / pbTest.lua 6 个变化，其它模块一个字都没动）。

    另外落盘前会和磁盘旧内容逐字节比，一样就**不写**（mtime 不变，IDE 和增量编译
    不会被无意义触发）。跑完会打一行汇总：

        [genProto] 产物: 更新 0 个, 未变 27 个（未变的文件不落盘）

    实现见 genProto.erl 的 buildStamp/1（占位符）与 writeOut/2（填指纹 + 比对写盘）。
    注意：指纹覆盖整份内容，所以**手改过的产物**再生成一次一定会被覆盖回去——这是故意的。

性能对比协议见 `proto/3_bench.mpdf`；测试环境、流程与结果解读见 **[test/TESTING.md](test/TESTING.md)**（与根 README 分开维护）。

# 各种数据类型的编码格式(字节序大端存储， string用utf8编码)

    int8：               直接存8bit的值       
    uint8：              直接存8bit的值  
    int16：              直接存16bit的值
    uint16：             直接存16bit的值
    int32：              直接存32bit的值
    uint32：             直接存32bit的值
    int64：              直接存64bit的值
    uint64：             直接存64bit的值
    integer：            如果值在int8范围区间: 8bit的Tag 值为8 + 8bit的值; 如果值在int16范围区间: 8bit的Tag 值为16 + 16bit的值; 如果值在int32范围区间: 8bit的Tag 值为32 + 32bit的值; 如果值在int64范围区间: 8bit的Tag 值为64 + 64bit的值;
    number：             如果值是整数则：编码规则同 integer类型; 如果是浮点数: 如果值在float32范围区间  8bit的Tag 值为33 + 32bit的值; 如果值在float64范围区间  8bit的Tag 值为65 + 64bit的值;    
    string：             16bit的Tag 存放的字符串长度(长度不包含字符串结尾符) + 字符串的内容(内容不包含结字符串尾符号)         
    binary：             同 string 线格式：16bit长度 + 原始字节（不做 UTF-8 校验/转换）
    bytes：              同 binary 线格式：32bit长度 + 原始字节（不做 UTF-8 校验/转换）
                         唯一区别是长度前缀 16 -> 32 位，上限 65535 -> 4294967295；
                         解码时沿用与 string、binary 相同的共享切片/拷贝判定规则与阈值
                         (?BinaryShareSize / ?BinaryCopyRatio)，但代码是各自独立的一份
    float:               直接存放32bit的值
    double：             直接存放64bit的值
    bool：               占位8bit 如果为true 则存放的值为1 否则存放的值为0
    record(struct)：     如果是undefined 或者是空指针 则 8bit Tag 值为0, 否则 8bit的tag 值为1 + record的二进制数据
    list_+上面的数据类型的时候： 16bit的tag 用于存放 数组的长度 + 按数组顺序序列化每个元素的值的二进制数据(注意：如果列表类型为record(struct) 每个值序列化的时候并不会加 8bit的tag, 直接存record的二进制数据)
                         元素是 string/binary/bytes 时，每个元素还各自带自己的长度前缀（string/binary 16bit，bytes 32bit）
    map<K,V>：           16bit 元素个数 + 依次序列化每个 (K, V)；undefined/null/nil 等价于空 map（个数为 0）
                         Erlang 编码：`{MK$Num, MV$Num} <- maps:to_list(Map)`（OTP 26+ 可写 `{MK, MV} := Map`）
    oneof：              8bit tag（0=未设置，1..N 为分支序号）+ 选中分支 payload
                         Erlang 运行时形态：undefined | {BranchAtom, Value}（BranchAtom 为 oneof 内字段名）

### 关于消息接收转发解码和发送

	erlang通常会将接收到的消息由网关进程转发给其他工作进程， 建议先匹配消息id, 然后转发二进制消息到工作进程，然后由工作进程解码再处理
	同时广播消息可先编码成二进制之后再广播， 避免重复编码

### erl部分简单性能测评

	主要和gpb做简单对比测试
    gpb测试相关文件在test/gpb目录下
    测试协议：
    gpb:
    message test {
     	required string aa = 1;
     }
    
    message phoneNumber {
       	required test number = 1;
       	required int32 type  = 2;
    }
    
    message person {
      	required string name = 1;
      	required int32 integer = 2;
      	optional string email = 3;
      	repeated phoneNumber phone = 4;
    }
    
    message addressBook {
    	repeated  person person1 = 1;
    	repeated  person others = 2;
    }
    
    message tint32 {
        required int32 int1 = 1;
        required int32 int2 = 2;
        required int32 int3 = 3;
        required int32 int4 = 4;
        required int32 int5 = 5;
        required int32 int6 = 6;
        required int32 int7 = 7;
        required int32 int8 = 8;
        required int32 int9 = 9;
        required int32 int10 = 10;
    }
    genProto用的协议:
    
    test {
    	string aa;
    }
    
    phoneNumber{
        test number;
        int32 type;
    }
    
    person{
    	string name;
    	int32 id;
    	string email;
    	list[phoneNumber] phone;
    }
    
    addressBook {
        list[person] person;
    	list[person] other;
    }
    
    tint32{
        int32 int1;
        int32 int2;
        int32 int3;
        int32 int4;
        int32 int5;
        int32 int6;
        int32 int7;
        int32 int8;
        int32 int9;
        int32 int10;
    }
    测试运行三次 每次100万次循环
    tint32 gpb-------->>
        tint32 encode:
            > timer:tc(mytest, encode_int32, [1000000]).
            {9625000,ok}
            > timer:tc(mytest, encode_int32, [1000000]).
            {9000000,ok}
            > timer:tc(mytest, encode_int32, [1000000]).
            {9969000,ok}
            
        tin32 decode:
            > timer:tc(mytest, decode_int32, [1000000]).
            {6217994,ok}
            > timer:tc(mytest, decode_int32, [1000000]).
            {6187993,ok}
            > timer:tc(mytest, decode_int32, [1000000]).
            {6265994,ok}
            
        size:
            > BTInt32 = mytest:decode_int32(1).
            <<8,1,16,255,255,255,255,255,255,255,255,255,1,24,128,1,
              32,128,255,255,255,255,255,255,255,255,1,40,128,...>>
            31> byte_size(BTInt32).              
            74
    tint32 genProto ------->>
        tint32 encode:
            > timer:tc(test, encode_int32, [1000000]).
            {328999,ok}
            > timer:tc(test, encode_int32, [1000000]).
            {328000,ok}
            > timer:tc(test, encode_int32, [1000000]).
            {344000,ok}
        
        tint32 decode:
            > timer:tc(test, decode_int32, [1000000]).
            {328000,ok}
            > timer:tc(test, decode_int32, [1000000]).
            {328000,ok}
            > timer:tc(test, decode_int32, [1000000]).
            {329000,ok}
            
        size:
            > BTInt32 = test:decode_int32(1).  
            <<0,11,0,0,0,1,255,255,255,255,0,0,0,128,255,255,255,128,
              0,1,0,0,255,255,0,0,125,43,117,...>>
            > byte_size(BTInt32).
            42
    ===============================================================================
    ===============================================================================        
    addressBook gpb-------->>
        addressBook encode:
            > timer:tc(mytest, encode_addressBook, [1000000]).
            {9108990,ok}
            > timer:tc(mytest, encode_addressBook, [1000000]).
            {8999991,ok}
            > timer:tc(mytest, encode_addressBook, [1000000]).
            {9031991,ok}
    
        addressBook decode:
            > timer:tc(mytest, decode_addressBook, [1000000]).
            {5702995,ok}
            > timer:tc(mytest, decode_addressBook, [1000000]).
            {5764994,ok}
            > timer:tc(mytest, decode_addressBook, [1000000]).
            {5718995,ok}
        size:
            > BAddr = mytest:decode_addressBook(1).
            <<10,43,10,5,65,108,105,99,101,16,144,78,34,15,10,11,10,9,
              49,50,51,52,53,54,55,56,57,16,1,...>>
            > byte_size(BAddr).                    
            75
    addressBook genProto -------->>
        addressBook encode:
            > timer:tc(test, encode_addressBook, [1000000]).
            {4186995,ok}
            > timer:tc(test, encode_addressBook, [1000000]).
            {4202996,ok}
            > timer:tc(test, encode_addressBook, [1000000]).
            {4202996,ok}
        addressBook decode:
            > timer:tc(test, decode_addressBook, [1000000]).
            {2749997,ok}
            > timer:tc(test, decode_addressBook, [1000000]).
            {2812997,ok}
            > timer:tc(test, decode_addressBook, [1000000]).
            {2812997,ok}
        size:
            BAddr = test:decode_addressBook(1).  
            <<0,4,0,2,0,5,65,108,105,99,101,0,0,39,16,0,0,0,2,1,0,9,
              49,50,51,52,53,54,55,...>>
            67> byte_size(BAddr). 
            83
