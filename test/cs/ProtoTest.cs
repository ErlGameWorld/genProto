using System.Collections;
using System.Globalization;
using System.Reflection;
using System.Text.Json;
using GenProto;
using MiscUtil.Conversion;
using MiscUtil.IO;

namespace GenProtoTest;

/// <summary>
/// C# 侧的全量 round-trip 断言，用例集与 test/erl/protoTest.erl 一一对应。
/// 运行：dotnet run --project ProtoTest.csproj -c Release
///
/// 和 CodecTest 的分工：
///   CodecTest  只跑跨语言共用的 5 条向量（要跟其它语言对字节、对 json）
///   ProtoTest  跑本语言能表达的边界值：各宽度 min/max、空容器、allType 的 56 个
///              字段全量矩阵、嵌套/同类型多列表
///
/// 写用例时必须遵守（否则会误报失败）：
///   1. string / List / 子 record 字段的默认值都是 null。C# 端 record 字段没有
///      nil 标志，null 时一个字节都不写，所以每个字段都必须显式赋值（空串给 ""，
///      空列表给 new List&lt;T&gt;()，子 record 给 new union()）。
///   2. number 是 double，只有 2^53 的精度，integer / number 的极值用
///      ±9007199254740991；integer 本身是 long，可以整段 int64。
///   3. float 字段只能放 float32 能精确表示的值（1.5 / -2.25 / 65536.0 …）。
/// </summary>
internal static class ProtoTestProgram
{
    private static int _count;

    public static int Main(string[] args)
    {
        if (args.Contains("--cross"))
        {
            try
            {
                CrossDecode();
                return 0;
            }
            catch (Exception ex)
            {
                Console.Error.WriteLine($"protoTest.cs --cross FAILED: {ex.Message}");
                return 1;
            }
        }

        Console.WriteLine("protoTest.cs");
        try
        {
            Scalars();
            Lists();
            Structs();
            AllTypes();
            ExportProtoVectors();
            Console.WriteLine($"protoTest.cs: {_count} cases all ok");
            return 0;
        }
        catch (Exception ex)
        {
            Console.Error.WriteLine($"protoTest.cs FAILED: {ex.Message}");
            return 1;
        }
    }

    // ========================================================================
    // 编解码与断言
    // ========================================================================

    private static void Run<T>(string name, T term)
        where T : class, ProtocolCore.ISerialize, ProtocolCore.IDeserialize<T>, new()
    {
        var bytes = term.Serialize();

        using var ms = new MemoryStream(bytes);
        using var br = new EndianBinaryReader(EndianBitConverter.Big, ms);
        var back = new T();
        back.Deserialize(br);

        if (ms.Position != bytes.Length)
        {
            throw new Exception(
                $"{name}: decoded {ms.Position} of {bytes.Length} bytes (stream misaligned)");
        }

        Eq(term, back, name);
        _count++;
        Console.WriteLine($"  [cs round-trip] {name,-24} {bytes.Length,4} B ok");
    }

    private static void Eq(object? a, object? b, string path)
    {
        if (a is null && b is null) return;
        if (a is null || b is null)
        {
            throw new Exception($"{path}: {Show(a)} != {Show(b)}");
        }

        var typeA = a.GetType();
        if (typeA != b.GetType())
        {
            throw new Exception($"{path}: type {typeA.Name} != {b.GetType().Name}");
        }

        switch (a)
        {
            case string sa:
                if (sa != (string)b) throw new Exception($"{path}: \"{sa}\" != \"{b}\"");
                return;

            case byte[] ba:
            {
                var bb = (byte[])b;
                if (ba.Length != bb.Length)
                {
                    throw new Exception($"{path}: bytes length {ba.Length} != {bb.Length}");
                }
                for (var i = 0; i < ba.Length; i++)
                {
                    if (ba[i] != bb[i]) throw new Exception($"{path}[{i}]: {ba[i]} != {bb[i]}");
                }
                return;
            }

            case IDictionary da:
            {
                var db = (IDictionary)b;
                if (da.Count != db.Count) throw new Exception($"{path}: map size {da.Count} != {db.Count}");
                foreach (DictionaryEntry entry in da)
                {
                    if (!db.Contains(entry.Key))
                    {
                        throw new Exception($"{path}: missing key {entry.Key}");
                    }
                    Eq(entry.Value, db[entry.Key], $"{path}[{entry.Key}]");
                }
                return;
            }

            case IList la:
            {
                var lb = (IList)b;
                if (la.Count != lb.Count) throw new Exception($"{path}: list size {la.Count} != {lb.Count}");
                for (var i = 0; i < la.Count; i++)
                {
                    Eq(la[i], lb[i], $"{path}[{i}]");
                }
                return;
            }

            case ValueTuple<byte, object> va:
            {
                var vb = (ValueTuple<byte, object>)b;
                if (va.Item1 != vb.Item1)
                {
                    throw new Exception($"{path}: tag {va.Item1} != {vb.Item1}");
                }
                Eq(va.Item2, vb.Item2, $"{path}.value");
                return;
            }
        }

        if (typeA.IsPrimitive)
        {
            if (!a.Equals(b)) throw new Exception($"{path}: {a} != {b}");
            return;
        }

        // 生成的 record 类：逐 public 字段比较（没有重写 Equals）
        foreach (var field in typeA.GetFields(BindingFlags.Public | BindingFlags.Instance))
        {
            Eq(field.GetValue(a), field.GetValue(b), $"{path}.{field.Name}");
        }
    }

    private static string Show(object? v) => v is null ? "null" : v.ToString() ?? "?";

    /// <summary>导出 allType 的实际字节，供 compare_proto_vectors 四语言比对。</summary>
    private static void ExportProtoVectors()
    {
        var cases = new (string Name, allType Msg)[]
        {
            ("allType_zero", AllTypeZero()),
            ("allType_min", AllTypeMin()),
            ("allType_max", AllTypeMax()),
            ("allType_floats", AllTypeFloats()),
        };
        var doc = new
        {
            lang = "cs",
            cases = cases.Select(c => new
            {
                name = c.Name,
                body_hex = Convert.ToHexString(c.Msg.Serialize()).ToLowerInvariant(),
            }).ToArray(),
        };
        var path = Path.GetFullPath(Path.Combine(
            AppContext.BaseDirectory, "..", "..", "..", "..", "vectors", "proto_cs.json"));
        File.WriteAllText(path,
            JsonSerializer.Serialize(doc, new JsonSerializerOptions { WriteIndented = true }) + "\n");
        Console.WriteLine($"  [export] {path} ({cases.Length} cases)");
    }

    // ========================================================================
    // 用例集合
    // ========================================================================

    // 标量：每种宽度都取 min/max，验证符号位和位宽没写反
    // ========================================================================
    // 跨语言解码：解其它语言编出的字节，dump 出来给 compare_xdecode 对照
    // ========================================================================
    //
    // compare_proto_vectors 只证明「同一份数据四语言编出的字节一样」，推不出
    // 「A 写的 B 能读懂」。这里每种语言都去解另外三语言的字节，把解出来的数据
    // dump 成 JSON，再由 compare_xdecode.ts 逐字段对照。
    //
    // dump 里刻意不出现裸 JSON number：整数写成 "i:123"（JS 的 number 只有 2^53，
    // uint64 会失真），浮点写成 "d:<double 位模式 hex>"（避开浮点格式化差异）。

    private static readonly JsonSerializerOptions CrossJsonOptions = new()
    {
        WriteIndented = true,
        Encoder = System.Text.Encodings.Web.JavaScriptEncoder.UnsafeRelaxedJsonEscaping,
    };

    private static void CrossDecode()
    {
        var vectorsDir = Path.GetFullPath(
            Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", "vectors"));

        var sources = new List<(string Lang, Dictionary<string, string> Cases)>();
        foreach (var lang in new[] { "erl", "ts", "cs", "lua" })
        {
            var path = Path.Combine(vectorsDir, $"proto_{lang}.json");
            if (!File.Exists(path)) continue;
            using var doc = JsonDocument.Parse(File.ReadAllText(path));
            var map = new Dictionary<string, string>();
            foreach (var c in doc.RootElement.GetProperty("cases").EnumerateArray())
            {
                map[c.GetProperty("name").GetString()!] = c.GetProperty("body_hex").GetString()!;
            }
            sources.Add((lang, map));
        }

        var names = new[] { "allType_zero", "allType_min", "allType_max", "allType_floats" };
        var cases = names.Select(name =>
        {
            var decoded = new Dictionary<string, object?>();
            foreach (var (lang, map) in sources)
            {
                if (!map.TryGetValue(name, out var hex)) continue;
                var bytes = Convert.FromHexString(hex);

                var msg = new allType();
                using (var ms = new MemoryStream(bytes))
                using (var reader = new EndianBinaryReader(EndianBitConverter.Big, ms))
                {
                    msg.Deserialize(reader);
                }

                // 解完再编回去必须一字不差：能拦住「漏读某字段、编码时也刚好不写它」
                var again = msg.Serialize();
                if (!again.AsSpan().SequenceEqual(bytes))
                {
                    throw new Exception(
                        $"{name}: re-encode after decoding {lang} bytes differs " +
                        $"({again.Length} vs {bytes.Length} bytes)");
                }
                decoded[lang] = DumpValue(msg);
            }
            return new { name, decoded };
        }).ToArray();

        var outPath = Path.Combine(vectorsDir, "xdecode_cs.json");
        File.WriteAllText(outPath,
            JsonSerializer.Serialize(new { lang = "cs", cases }, CrossJsonOptions) + "\n");
        Console.WriteLine($"  [xdecode] cs <- {sources.Count} source(s), {cases.Length} cases");
    }

    private static object? DumpValue(object? v) => v switch
    {
        null => null,
        bool b => b,
        string s => "s:" + s,
        float f => DumpFloat(f),
        double d => DumpFloat(d),
        // 整数一律十进制字符串，永远不丢精度；上层 SDK 的 number 才是 double
        sbyte or byte or short or ushort or int or uint or long or ulong =>
            "i:" + Convert.ToString(v, CultureInfo.InvariantCulture),
        IList list => list.Cast<object?>().Select(DumpValue).ToList(),
        _ => DumpRecord(v),
    };

    /// <summary>浮点按「数学值」判：整数值且能放进 2^53 就写成整数形式。</summary>
    private static string DumpFloat(double v) =>
        v == Math.Floor(v) && Math.Abs(v) <= 9007199254740991.0
            ? "i:" + ((long)v).ToString(CultureInfo.InvariantCulture)
            : "d:" + unchecked((ulong)BitConverter.DoubleToInt64Bits(v)).ToString("x16");

    private static Dictionary<string, object?> DumpRecord(object v)
    {
        var dumped = new Dictionary<string, object?>();
        var fields = v.GetType()
            .GetFields(BindingFlags.Public | BindingFlags.Instance)
            .OrderBy(f => f.Name, StringComparer.Ordinal);
        foreach (var field in fields)
        {
            if (field.Name == "msgId") continue;
            dumped[field.Name] = DumpValue(field.GetValue(v));
        }
        return dumped;
    }

    private static void Scalars()
    {
        Run("tbool_true", new tbool { flag = true });
        Run("tbool_false", new tbool { flag = false });
        Run("tint8_minmax", new tint8 { int1 = -128, int2 = 127 });
        Run("tuint8_minmax", new tuint8 { int1 = 0, int2 = 255 });
        Run("tint16_minmax", new tint16 { int1 = -32768, int2 = 32767 });
        Run("tuint16_minmax", new tuint16 { int1 = 0, int2 = 65535 });

        // 10 个同类型字段，值全不同：能抓出「临时变量复用导致串字段」
        Run("tint32_10fields", new tint32
        {
            int1 = -2147483648, int2 = 2147483647, int3 = -1, int4 = 0, int5 = 1,
            int6 = -128, int7 = 127, int8 = 65536, int9 = -65536, int10 = 678665,
        });
        Run("tuint32_minmax", new tuint32 { int1 = 0, int2 = 4294967295 });
        Run("tint64_minmax", new tint64 { int1 = long.MinValue, int2 = long.MaxValue });
        Run("tuint64_minmax", new tuint64 { int1 = 0, int2 = ulong.MaxValue });

        // 变长整数（zigzag），和大端定宽是两套编码：8/16/32/64 四个位宽走一遍
        Run("tinteger_zigzag", new tinteger
        {
            int1 = long.MinValue, int2 = long.MaxValue, int3 = -1, int4 = 0,
            int5 = 1, int6 = -128, int7 = 127, int8 = 65536,
        });

        // number：整数/浮点自适应。float1 走 32 位分支，float2 超 float32 上界走 64 位
        Run("tnumber_both_branch", new tnumber
        {
            int1 = -9007199254740991, int2 = 9007199254740991, int3 = -1, int4 = 0,
            int5 = 1, int6 = 2147483647, int7 = -2147483648, int8 = 128,
            float1 = 1.5, float2 = 1.0e300,
        });

        Run("tfloat_exact", new tfloat { int1 = 1.5f, int2 = -2.25f });
        Run("tdouble", new tdouble { int1 = 3.141592653589793, int2 = -1.0e300 });
        Run("tstring_empty_cjk", new tstring { int1 = "", int2 = "这是一个测试" });
    }

    // 列表：空列表 + 边界元素，验证 16 位长度前缀和元素编码
    private static void Lists()
    {
        Run("tlistbool", new tlistbool { int1 = new List<bool> { true, false, true, false } });
        Run("tlistint8", new tlistint8 { int1 = new List<sbyte> { -128, -1, 0, 127 } });
        Run("tlistuint8", new tlistuint8 { int1 = new List<byte> { 0, 1, 127, 255 } });
        Run("tlistint16", new tlistint16 { int1 = new List<short> { -32768, 0, 32767 } });
        Run("tlistuint16", new tlistuint16 { int1 = new List<ushort> { 0, 65535 } });

        Run("tlistint32_empty", new tlistint32 { int1 = new List<int>() });
        Run("tlistint32_full", new tlistint32
        {
            int1 = new List<int> { -2147483648, -1, 0, 1, 2147483647 },
        });
        Run("tlistuint32", new tlistuint32 { int1 = new List<uint> { 0, 4294967295 } });
        Run("tlistint64", new tlistint64 { int1 = new List<long> { long.MinValue, long.MaxValue } });
        Run("tlistuint64", new tlistuint64 { int1 = new List<ulong> { 0, ulong.MaxValue } });
        Run("tlistinteger", new tlistinteger
        {
            int1 = new List<long> { long.MinValue, -1, 0, long.MaxValue },
        });
        Run("tlistnumber", new tlistnumber
        {
            int1 = new List<double> { -128, 0, 127, 1.5, 1.0e300 },
        });
        Run("tlistfloat", new tlistfloat { int1 = new List<float> { 1.5f, -2.25f, 65536f, 0.5f } });
        Run("tlistdouble", new tlistdouble
        {
            int1 = new List<double> { 3.141592653589793, -1.0e300 },
        });
        Run("tliststring", new tliststring { int1 = new List<string> { "", "abc", "汉字" } });
        Run("tlistunion", new tlistunion
        {
            int1 = new List<union>
            {
                new() { test = "", type = 0 },
                new() { test = "x", type = 1 },
            },
        });
    }

    /// <summary>null 的 string 必须写 0 长度前缀，否则后面的字段整体错位。</summary>
    private static void NullKeepsAligned()
    {
        var m = new tstring { int1 = null!, int2 = "tail" };
        var back = new tstring();
        back.Deserialize(m.Serialize());
        if (back.int1 != "") throw new Exception($"null string: decoded {Show(back.int1)}");
        if (back.int2 != "tail") throw new Exception($"null string: tail shifted to {Show(back.int2)}");
        _count++;
        Console.WriteLine($"  [cs round-trip] {"tstring_null_aligned",-24} {m.Serialize().Length,4} B ok");
    }

    // 结构：空 record / 嵌套 / 同类型双列表 / binary / map / oneof
    private static void Structs()
    {
        Run("test_one_field", new test { aa = "hello" });

        static phoneNumber Leaf(string aa, int type) =>
            new() { number = new test { aa = aa }, type = type };

        Run("phoneNumber", Leaf("123456789", 2));

        Run("person_nested", new person
        {
            name = "Alice",
            id = 10000,
            email = "a@b.c",
            phone = new List<phoneNumber> { Leaf("111", 1), Leaf("222", 2) },
        });

        // 两个 list[person]：内容故意不同，验证同类型多列表不串值
        Run("addressBook_two_lists", new addressBook
        {
            person = new List<person>
            {
                new() { name = "Alice", id = 1, email = "", phone = new List<phoneNumber> { Leaf("1", 1) } },
            },
            other = new List<person>
            {
                new() { name = "Bob", id = 2, email = "b@b", phone = new List<phoneNumber>() },
                new() { name = "Cid", id = 3, email = "", phone = new List<phoneNumber>() },
            },
        });

        Run("testnull_empty", new testnull());

        // null 的 string / byte[] 也要写长度 0，否则读端会把后面字段的字节吃掉
        NullKeepsAligned();

        Run("tbinary_empty", new tbinary
        {
            data = Array.Empty<byte>(),
            chunks = new List<byte[]>(),
        });
        Run("tbinary_full", new tbinary
        {
            data = new byte[] { 0, 1, 2, 255 },
            chunks = new List<byte[]>
            {
                Array.Empty<byte>(),
                new byte[] { 120 },
                new byte[] { 1, 2, 3 },
            },
        });

        Run("tmap_empty", new tmap
        {
            attrs = new Dictionary<string, int>(),
            names = new Dictionary<int, string>(),
            phones = new Dictionary<string, phoneNumber>(),
        });
        Run("tmap_full", new tmap
        {
            attrs = new Dictionary<string, int> { ["a"] = 1, ["b"] = -1 },
            names = new Dictionary<int, string> { [1] = "x", [-1] = "y" },
            phones = new Dictionary<string, phoneNumber> { ["p"] = Leaf("n", 7) },
        });

        Run("toneof_all_nil", new toneof
        {
            reason = 0, item = null, item2 = null, tip = "",
        });
        Run("toneof_scalar", new toneof
        {
            reason = 1, item = (1, (object)100), item2 = null, tip = "hi",
        });
        Run("toneof_string", new toneof
        {
            reason = 2, item = null, item2 = (2, (object)"c1"), tip = "",
        });
        Run("toneof_record", new toneof
        {
            reason = 3, item = (3, (object)Leaf("138", 2)), item2 = null, tip = "ok",
        });
    }

    private static allType AllTypeZero() =>
        EmptyLists(new allType
        {
            string1 = "",
            string2 = "",
        });

    private static allType AllTypeMin() =>
        new allType
        {
            flag = false,
            v8 = -128, uv8 = 0, v16 = -32768, uv16 = 0,
            v32 = -2147483648, uv32 = 0,
            v64 = long.MinValue, uv64 = 0,
            inte8 = -128, uinte8 = 0, inte16 = -32768, uinte16 = 0,
            inte32 = -2147483648, uinte32 = 0,
            inte64 = (long)IntTsMin, uinte64 = 0,
            num8 = -128, unum8 = 0, num16 = -32768, unum16 = 0,
            num32 = -2147483648, unum32 = 0,
            num64 = IntTsMin, unum64 = 0,
            numfloat = 0, numdouble = 0,
            f32 = -1.5f, f64 = -1.0e300,
            string1 = "", string2 = "",
            uval = new union { test = "", type = -2147483648 },
            lbool = new List<bool> { false },
            lint8 = new List<sbyte> { -128 },
            luint8 = new List<byte> { 0 },
            lint16 = new List<short> { -32768 },
            luint16 = new List<ushort> { 0 },
            lint32 = new List<int> { -2147483648 },
            luint32 = new List<uint> { 0 },
            lint64 = new List<long> { long.MinValue },
            luint64 = new List<ulong> { 0 },
            linte8 = new List<long> { -128 },
            linte16 = new List<long> { -32768 },
            linte32 = new List<long> { -2147483648 },
            linte64 = new List<long> { (long)IntTsMin },
            lnum8 = new List<double> { -128 },
            lnum16 = new List<double> { -32768 },
            lnum32 = new List<double> { -2147483648 },
            lnum64 = new List<double> { IntTsMin },
            lnfloat32 = new List<double> { -1.5 },
            lnfloat64 = new List<double> { -1.0e300 },
            lfloat = new List<float> { -1.5f },
            ldouble = new List<double> { -1.0e300 },
            lstring = new List<string> { "" },
            lunion = new List<union> { new() { test = "", type = 0 } },
        };

    private static allType AllTypeMax() =>
        new allType
        {
            flag = true,
            v8 = 127, uv8 = 255, v16 = 32767, uv16 = 65535,
            v32 = 2147483647, uv32 = 4294967295,
            v64 = long.MaxValue, uv64 = 9223372036854775807,
            inte8 = 127, uinte8 = 255, inte16 = 32767, uinte16 = 65535,
            inte32 = 2147483647, uinte32 = 4294967295,
            inte64 = (long)IntTsMax, uinte64 = (long)IntTsMax,
            num8 = 127, unum8 = 255, num16 = 32767, unum16 = 65535,
            num32 = 2147483647, unum32 = 4294967295,
            num64 = IntTsMax, unum64 = IntTsMax,
            numfloat = 1.5, numdouble = 1.0e300,
            f32 = 1.5f, f64 = 1.0e300,
            string1 = "this is a test!!!!", string2 = "这是一个测试",
            uval = new union { test = "u", type = 2147483647 },
            lbool = new List<bool> { true, false },
            lint8 = new List<sbyte> { 127 },
            luint8 = new List<byte> { 255 },
            lint16 = new List<short> { 32767 },
            luint16 = new List<ushort> { 65535 },
            lint32 = new List<int> { 2147483647 },
            luint32 = new List<uint> { 4294967295 },
            lint64 = new List<long> { long.MaxValue },
            luint64 = new List<ulong> { 9223372036854775807 },
            linte8 = new List<long> { 127 },
            linte16 = new List<long> { 32767 },
            linte32 = new List<long> { 2147483647 },
            linte64 = new List<long> { (long)IntTsMax },
            lnum8 = new List<double> { 127 },
            lnum16 = new List<double> { 32767 },
            lnum32 = new List<double> { 2147483647 },
            lnum64 = new List<double> { IntTsMax },
            lnfloat32 = new List<double> { 1.5 },
            lnfloat64 = new List<double> { 1.0e300 },
            lfloat = new List<float> { 1.5f },
            ldouble = new List<double> { 1.0e300 },
            lstring = new List<string> { "abc", "汉字" },
            lunion = new List<union>
            {
                new() { test = "a", type = 1 },
                new() { test = "", type = 0 },
            },
        };

    private static allType AllTypeFloats() =>
        EmptyLists(new allType
        {
            string1 = "",
            string2 = "",
            f32 = 1.5f, f64 = -1.0e300,
            numfloat = 0.1, numdouble = 1.0e300,
            lfloat = new List<float> { 1.5f },
            ldouble = new List<double> { -1.0e300 },
            lnfloat32 = new List<double> { 1.5 },
            lnfloat64 = new List<double> { -1.0e300 },
        });

    // allType：56 个字段一次覆盖全部标量与列表。
    // 三个方向：全默认 / 全最小 / 全最大；另外单独一条只改浮点。
    private const double IntTsMin = -9007199254740991; // integer / number 只有 2^53
    private const double IntTsMax = 9007199254740991;

    /// <summary>把 allType 的 23 个列表字段都填空 List（C# 默认是 null，decode 出来是空 List）。</summary>
    private static allType EmptyLists(allType m)
    {
        m.lbool ??= new List<bool>();
        m.lint8 ??= new List<sbyte>();
        m.luint8 ??= new List<byte>();
        m.lint16 ??= new List<short>();
        m.luint16 ??= new List<ushort>();
        m.lint32 ??= new List<int>();
        m.luint32 ??= new List<uint>();
        m.lint64 ??= new List<long>();
        m.luint64 ??= new List<ulong>();
        m.linte8 ??= new List<long>();
        m.linte16 ??= new List<long>();
        m.linte32 ??= new List<long>();
        m.linte64 ??= new List<long>();
        m.lnum8 ??= new List<double>();
        m.lnum16 ??= new List<double>();
        m.lnum32 ??= new List<double>();
        m.lnum64 ??= new List<double>();
        m.lnfloat32 ??= new List<double>();
        m.lnfloat64 ??= new List<double>();
        m.lfloat ??= new List<float>();
        m.ldouble ??= new List<double>();
        m.lstring ??= new List<string>();
        m.lunion ??= new List<union>();
        return m;
    }

    private static void AllTypes()
    {
        // C# 的 List 字段默认是 null，而 decode 出来一定是空 List，所以"全默认"这条
        // 要显式给空列表，否则比的不是同一件事
        Run("allType_zero", AllTypeZero());

        Run("allType_min", AllTypeMin());

        Run("allType_max", AllTypeMax());

        Run("allType_floats", AllTypeFloats());
    }
}
