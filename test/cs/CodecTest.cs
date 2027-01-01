using System;
using System.Collections.Generic;
using System.IO;
using System.Text.Json;
using GenProto;
using MiscUtil.Conversion;
using MiscUtil.IO;

namespace GenProtoTest;

internal static class Program
{
    private static string VectorsDir =>
        Path.GetFullPath(Path.Combine(AppContext.BaseDirectory, "..", "..", "..", "..", "vectors"));

    public static int Main(string[] args)
    {
        Console.WriteLine("CodecTest.cs");
        try
        {
            RoundTrip();
            BytesmapMulti();
            BytesOver16();
            DecodeErlangVectors();
            ExportCrossVectors();
            Console.WriteLine("CodecTest.cs: all ok");
            return 0;
        }
        catch (Exception ex)
        {
            Console.Error.WriteLine($"CodecTest FAILED: {ex.Message}");
            return 1;
        }
    }

    private static void RoundTrip()
    {
        RoundTripPhone();
        RoundTripTbinary();
        RoundTripTbytes();
        RoundTripTbytesmap();
        RoundTripTmap();
        RoundTripToneof();
    }

    private static void RoundTripPhone()
    {
        var m = new phoneNumber
        {
            number = new test { aa = "hello" },
            type = 100
        };
        var body = m.Serialize();
        var d = new phoneNumber();
        d.Deserialize(body);
        Console.WriteLine("  [cs round-trip] phoneNumber_simple ok");
    }

    private static void RoundTripTbinary()
    {
        var m = new tbinary
        {
            data = new byte[] { 1, 2, 3 },
            chunks = new List<byte[]> { new byte[] { 4, 5 }, new byte[] { 6 } }
        };
        var body = m.Serialize();
        var d = new tbinary();
        d.Deserialize(body);
        Console.WriteLine("  [cs round-trip] tbinary_basic ok");
    }

    private static void RoundTripTbytes()
    {
        var m = new tbytes
        {
            data = new byte[] { 1, 2, 3 },
            chunks = new List<byte[]> { new byte[] { 4, 5 }, new byte[] { 6 } }
        };
        var body = m.Serialize();
        // (4+3) + 2 + (4+2) + (4+1)
        if (body.Length != 20) throw new Exception($"tbytes body size {body.Length}");

        var d = new tbytes();
        d.Deserialize(body);
        if (d.data.Length != 3 || d.chunks.Count != 2 || d.chunks[1][0] != 6)
            throw new Exception($"tbytes round-trip: data={d.data?.Length}[{string.Join(",", d.data ?? Array.Empty<byte>())}] " +
                                $"chunks={d.chunks?.Count} c0={d.chunks?[0]?.Length} c1={d.chunks?[1]?.Length} " +
                                $"hex={BitConverter.ToString(body)}");
        Console.WriteLine("  [cs round-trip] tbytes_basic ok");
    }

    /// <summary>map&lt;string,bytes&gt; 的 value 与 oneof 的 bytes 分支（与单字段 / list 不同的代码路径）。
    /// 进 vectors，所以 map 只用 1 项（多元素的遍历顺序各语言不同，无法逐字节比）。</summary>
    private static void RoundTripTbytesmap()
    {
        var m = new tbytesmap
        {
            blobs = new Dictionary<string, byte[]> { ["k1"] = new byte[] { 10, 20 } },
            code = 7,
            payload = (2, (object)new byte[] { 30, 40, 50 })
        };
        var body = m.Serialize();
        // map: 2 + (2+2) + (4+2) = 12 | code: 4 | oneof: 1 + (4+3) = 8
        if (body.Length != 24) throw new Exception($"tbytesmap body size {body.Length}");
        var d = new tbytesmap();
        d.Deserialize(body);
        var pv = d.payload;
        if (d.blobs.Count != 1 || d.code != 7 ||
            !d.blobs["k1"].SequenceEqual(new byte[] { 10, 20 }) ||
            pv?.tag != 2 || pv?.value is not byte[] pvBin || pvBin.Length != 3)
            throw new Exception("tbytesmap round-trip");
        Console.WriteLine("  [cs round-trip] tbytesmap_basic ok");
    }

    /// <summary>多元素 map&lt;string,bytes&gt; + oneof 的三种形态（不进 vectors）</summary>
    private static void BytesmapMulti()
    {
        var blobs = new Dictionary<string, byte[]>
        {
            ["b"] = new byte[] { 1, 2 },
            ["a"] = Array.Empty<byte>(),
            ["c"] = new byte[] { 3, 4, 5, 6 },
        };
        (byte tag, object value)?[] payloads = {
            (2, (object)new byte[] { 9, 8, 7 }),
            (1, (object)42),
            null,
        };
        foreach (var payload in payloads)
        {
            var m = new tbytesmap { blobs = blobs, code = 7, payload = payload };
            var back = new tbytesmap();
            back.Deserialize(m.Serialize());
            if (back.blobs.Count != 3 || back.code != 7)
                throw new Exception("bytesmap multi round-trip");
        }
        Console.WriteLine("  [cs bytesmap] map 3 entries + oneof(num/blob/null) ok");
    }

    /// <summary>bytes 的 32 位前缀要突破 string/binary 的 65535 上限（不进 vectors，避免 hex 体积）</summary>
    private static void BytesOver16()
    {
        var big = new byte[70000];
        for (var i = 0; i < 35000; i++) { big[2 * i] = 0; big[2 * i + 1] = 255; }
        var m = new tbytes { data = big, chunks = new List<byte[]> { big, Array.Empty<byte>() } };
        var body = m.Serialize();
        // (4+70000) + 2 + (4+70000) + (4+0)
        if (body.Length != 140014) throw new Exception($"bytes>65535 size {body.Length}");
        var back = new tbytes();
        back.Deserialize(body);
        if (back.data.Length != 70000 || back.chunks.Count != 2)
            throw new Exception("bytes>65535 round-trip");
        Console.WriteLine($"  [cs bytes>65535] {body.Length} B ok");
    }

    private static void RoundTripTmap()
    {
        var m = new tmap
        {
            attrs = new Dictionary<string, int> { ["a"] = 1 },
            names = new Dictionary<int, string> { [1] = "x" },
            phones = new Dictionary<string, phoneNumber>()
        };
        var body = m.Serialize();
        var d = new tmap();
        d.Deserialize(body);
        Console.WriteLine("  [cs round-trip] tmap_full ok");
    }

    private static void RoundTripToneof()
    {
        var m = new toneof
        {
            reason = 1,
            item = (1, (object)100),
            item2 = null,
            tip = "hi"
        };
        var body = m.Serialize();
        var d = new toneof();
        d.Deserialize(body);
        Console.WriteLine("  [cs round-trip] toneof_gold_nil ok");
    }

    private static void DecodeErlangVectors()
    {
        var path = Path.Combine(VectorsDir, "codec_vectors.json");
        using var doc = JsonDocument.Parse(File.ReadAllText(path));
        foreach (var c in doc.RootElement.GetProperty("cases").EnumerateArray())
        {
            var name = c.GetProperty("name").GetString()!;
            var msgId = c.GetProperty("msgId").GetInt32();
            var bodyHex = c.GetProperty("body_hex").GetString()!;
            var body = HexToBytes(bodyHex);
            DecodeBody(msgId, body);
            Console.WriteLine($"  [cs decode erl vector] {name} ok");
        }
    }

    private static void DecodeBody(int msgId, byte[] body)
    {
        using var ms = new MemoryStream(body);
        using var br = new EndianBinaryReader(EndianBitConverter.Big, ms);
        switch (msgId)
        {
            case 2:
                new phoneNumber().Deserialize(br);
                break;
            case 37:
                new tbinary().Deserialize(br);
                break;
            case 60:
                new tbytes().Deserialize(br);
                break;
            case 61:
                new tbytesmap().Deserialize(br);
                break;
            case 38:
                new tmap().Deserialize(br);
                break;
            case 39:
                new toneof().Deserialize(br);
                break;
            default:
                throw new InvalidOperationException($"unsupported msgId {msgId}");
        }
    }

    private static void ExportCrossVectors()
    {
        var m = new toneof
        {
            reason = 0,
            item = null,
            item2 = null,
            tip = ""
        };
        var bodyHex = BytesToHex(m.Serialize());
        var outPath = Path.Combine(VectorsDir, "cross_cs_toneof_all_null.json");
        var json = $"{{\n  \"name\": \"toneof_all_null\",\n  \"msgId\": 39,\n  \"body_hex\": \"{bodyHex}\"\n}}\n";
        File.WriteAllText(outPath, json);
        Console.WriteLine($"  [cs export cross] {outPath}");
    }

    private static byte[] HexToBytes(string hex)
    {
        var bytes = new byte[hex.Length / 2];
        for (var i = 0; i < bytes.Length; i++)
            bytes[i] = Convert.ToByte(hex.Substring(i * 2, 2), 16);
        return bytes;
    }

    private static string BytesToHex(byte[] bytes)
    {
        return Convert.ToHexString(bytes).ToLowerInvariant();
    }
}
