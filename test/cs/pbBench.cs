// genProto 自动生成, 请勿手动修改 | 内容指纹 b950e253
#pragma warning disable CS8981 // mpdf message names are lowercase by convention
#pragma warning disable CS8618, CS8600, CS8601, CS8625 // generated DTO fields stay null until Deserialize fills them
using System;
using System.Collections;
using System.Collections.Generic;
using System.Data;
using System.IO;
using MiscUtil.Conversion;
using MiscUtil.IO;

namespace GenProto
{
	/// <summary>
	/// 基准测试用的叶子记录：比 comboLeaf 多一个 binary，方便压字节串编解码
	/// </summary>
	public class benchLeaf : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<benchLeaf>
	{
		public const int ProtoId = 53;
		public int id;       // 叶节点编号
		public string tag;   // 叶节点标签
		public byte[] blob;  // 附加二进制数据

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.WriteValue(id);
			binaryWriter.WriteValue(tag);
			binaryWriter.WriteValue(blob);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out id);
			binaryReader.ReadValue(out tag);
			binaryReader.ReadValue(out blob);
		}
	}
	public class tBenchScalar : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchScalar>
	{
		public const int ProtoId = 54;
		public int a1;     // int32 第 1 个
		public int a2;     // int32 第 2 个
		public int a3;     // int32 第 3 个
		public int a4;     // int32 第 4 个
		public int a5;     // int32 第 5 个
		public int a6;     // int32 第 6 个
		public int a7;     // int32 第 7 个
		public int a8;     // int32 第 8 个
		public long b1;    // int64 第 1 个
		public long b2;    // int64 第 2 个
		public long b3;    // int64 第 3 个
		public long b4;    // int64 第 4 个
		public string s1;  // 字符串 第 1 个
		public string s2;  // 字符串 第 2 个
		public string s3;  // 字符串 第 3 个
		public string s4;  // 字符串 第 4 个
		public byte[] p1;  // binary 第 1 个
		public byte[] p2;  // binary 第 2 个
		public byte[] p3;  // binary 第 3 个
		public byte[] p4;  // binary 第 4 个
		public bool f1;    // 布尔第 1 个
		public bool f2;    // 布尔第 2 个
		public float f3;   // 单精度
		public double f4;  // 双精度

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.WriteValue(a1);
			binaryWriter.WriteValue(a2);
			binaryWriter.WriteValue(a3);
			binaryWriter.WriteValue(a4);
			binaryWriter.WriteValue(a5);
			binaryWriter.WriteValue(a6);
			binaryWriter.WriteValue(a7);
			binaryWriter.WriteValue(a8);
			binaryWriter.WriteValue(b1);
			binaryWriter.WriteValue(b2);
			binaryWriter.WriteValue(b3);
			binaryWriter.WriteValue(b4);
			binaryWriter.WriteValue(s1);
			binaryWriter.WriteValue(s2);
			binaryWriter.WriteValue(s3);
			binaryWriter.WriteValue(s4);
			binaryWriter.WriteValue(p1);
			binaryWriter.WriteValue(p2);
			binaryWriter.WriteValue(p3);
			binaryWriter.WriteValue(p4);
			binaryWriter.WriteValue(f1);
			binaryWriter.WriteValue(f2);
			binaryWriter.WriteValue(f3);
			binaryWriter.WriteValue(f4);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out a1);
			binaryReader.ReadValue(out a2);
			binaryReader.ReadValue(out a3);
			binaryReader.ReadValue(out a4);
			binaryReader.ReadValue(out a5);
			binaryReader.ReadValue(out a6);
			binaryReader.ReadValue(out a7);
			binaryReader.ReadValue(out a8);
			binaryReader.ReadValue(out b1);
			binaryReader.ReadValue(out b2);
			binaryReader.ReadValue(out b3);
			binaryReader.ReadValue(out b4);
			binaryReader.ReadValue(out s1);
			binaryReader.ReadValue(out s2);
			binaryReader.ReadValue(out s3);
			binaryReader.ReadValue(out s4);
			binaryReader.ReadValue(out p1);
			binaryReader.ReadValue(out p2);
			binaryReader.ReadValue(out p3);
			binaryReader.ReadValue(out p4);
			binaryReader.ReadValue(out f1);
			binaryReader.ReadValue(out f2);
			binaryReader.ReadValue(out f3);
			binaryReader.ReadValue(out f4);
		}
	}
	public class tBenchList : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchList>
	{
		public const int ProtoId = 55;
		public List<int> scores;        // 大 int32 列表
		public List<string> labels;     // 字符串列表
		public List<byte[]> chunks;     // binary 列表
		public List<benchLeaf> items;   // 记录列表（本文件的叶子）
		public List<comboLeaf> extras;  // 记录列表（2_combo 的叶子）

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.WriteValue(scores);
			binaryWriter.WriteValue(labels);
			binaryWriter.WriteValue(chunks);
			binaryWriter.WriteValue(items);
			binaryWriter.WriteValue(extras);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out scores, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out labels, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out chunks, ProtocolCore.BasicTypeEnum.Binary);
			binaryReader.ReadValue(out items, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out extras, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	public class tBenchMap : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchMap>
	{
		public const int ProtoId = 56;
		public Dictionary<string, int> attrs;           // string -> int32
		public Dictionary<int, string> rev;             // int32 -> string
		public Dictionary<string, benchLeaf> lookup;    // string -> 记录
		public Dictionary<string, phoneNumber> phones;  // string -> 记录（0_test 的）
		public Dictionary<string, string> tags;         // string -> string

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.Write((ushort)(attrs?.Count ?? 0));
			if (attrs != null)
			{
				foreach (var __kv in attrs)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(rev?.Count ?? 0));
			if (rev != null)
			{
				foreach (var __kv in rev)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(lookup?.Count ?? 0));
			if (lookup != null)
			{
				foreach (var __kv in lookup)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(phones?.Count ?? 0));
			if (phones != null)
			{
				foreach (var __kv in phones)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(tags?.Count ?? 0));
			if (tags != null)
			{
				foreach (var __kv in tags)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __cnt = binaryReader.ReadUInt16();
				attrs = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					attrs[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				rev = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					rev[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				lookup = new Dictionary<string, benchLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new benchLeaf(); __v.Deserialize(binaryReader);
					lookup[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				phones = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					phones[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				tags = new Dictionary<string, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					tags[__k] = __v;
				}
			}
		}
	}
	public class tBenchOneof : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchOneof>
	{
		public const int ProtoId = 57;
		public int seq;                            // 序号，固定字段
		public (byte tag, object value)? reward;   // 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		public (byte tag, object value)? meta;     // 元信息 [1=code, 2=note]
		public (byte tag, object value)? payload;  // 载荷 [1=raw, 2=text, 3=blob]
		public string tip;                         // 提示语，验证 oneof 之后的字段偏移

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.WriteValue(seq);
			if (reward == null || reward.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (reward.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)reward.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)reward.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((benchLeaf)reward.Value.value).Serialize(binaryWriter);
						break;
					case 4:
						binaryWriter.Write((byte)4);
						((phoneNumber)reward.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (meta == null || meta.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (meta.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)meta.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)meta.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (payload == null || payload.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (payload.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((byte[])payload.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)payload.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((benchLeaf)payload.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(tip);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out seq);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						reward = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						reward = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						reward = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new benchLeaf(); __ov.Deserialize(binaryReader);
						reward = ((byte)3, (object)__ov);
						break;
					}
					case 4:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						reward = ((byte)4, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						meta = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						meta = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						meta = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						payload = null;
						break;
					case 1:
					{
						byte[] __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new benchLeaf(); __ov.Deserialize(binaryReader);
						payload = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out tip);
		}
	}
	public class tBenchNested : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchNested>
	{
		public const int ProtoId = 58;
		public benchLeaf root;              // 单条记录
		public phoneNumber contact;         // 另一模块的单条记录
		public comboLeaf leaf;              // 第三模块的单条记录
		public List<benchLeaf> children;    // 记录列表
		public List<phoneNumber> contacts;  // 记录列表

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			if (root != null)
			{
				binaryWriter.Write((byte)1);
				root.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (contact != null)
			{
				binaryWriter.Write((byte)1);
				contact.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (leaf != null)
			{
				binaryWriter.Write((byte)1);
				leaf.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(children);
			binaryWriter.WriteValue(contacts);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			if (binaryReader.ReadByte() != 0)
			{
				root = new benchLeaf();
				root.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				contact = new phoneNumber();
				contact.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				leaf = new comboLeaf();
				leaf.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out children, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out contacts, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// 所有类别混在一个协议里，是基准测试的主载荷
	/// </summary>
	public class tBenchHeavy : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tBenchHeavy>
	{
		public const int ProtoId = 59;
		public int seq;                                 // 序号
		public string title;                            // 标题
		public benchLeaf root;                          // 单条记录
		public List<benchLeaf> items;                   // 记录列表
		public List<int> scores;                        // 标量列表
		public List<string> labels;                     // 字符串列表
		public List<byte[]> chunks;                     // binary 列表
		public Dictionary<string, int> attrs;           // string -> int32
		public Dictionary<int, string> rev;             // int32 -> string
		public Dictionary<string, benchLeaf> lookup;    // string -> 记录
		public Dictionary<string, phoneNumber> phones;  // string -> 记录
		public (byte tag, object value)? reward;        // 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		public (byte tag, object value)? meta;          // 元信息 [1=code, 2=note]
		public byte[] payload;                          // 大块二进制
		public List<comboLeaf> extras;                  // 记录列表（2_combo 的叶子）

		public byte[] Serialize()
		{
			using var memoryStream = new MemoryStream();
			using var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
			Serialize(binaryWriter);
			return memoryStream.ToArray();
		}

		public void Deserialize(byte[] data)
		{
			using var memoryStream = new MemoryStream(data);
			using var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
			Deserialize(binaryReader);
		}
		public void Serialize(EndianBinaryWriter binaryWriter)
		{
			binaryWriter.WriteValue(seq);
			binaryWriter.WriteValue(title);
			if (root != null)
			{
				binaryWriter.Write((byte)1);
				root.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(items);
			binaryWriter.WriteValue(scores);
			binaryWriter.WriteValue(labels);
			binaryWriter.WriteValue(chunks);
			binaryWriter.Write((ushort)(attrs?.Count ?? 0));
			if (attrs != null)
			{
				foreach (var __kv in attrs)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(rev?.Count ?? 0));
			if (rev != null)
			{
				foreach (var __kv in rev)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(lookup?.Count ?? 0));
			if (lookup != null)
			{
				foreach (var __kv in lookup)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(phones?.Count ?? 0));
			if (phones != null)
			{
				foreach (var __kv in phones)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			if (reward == null || reward.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (reward.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)reward.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)reward.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((benchLeaf)reward.Value.value).Serialize(binaryWriter);
						break;
					case 4:
						binaryWriter.Write((byte)4);
						((phoneNumber)reward.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (meta == null || meta.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (meta.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)meta.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)meta.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(payload);
			binaryWriter.WriteValue(extras);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out seq);
			binaryReader.ReadValue(out title);
			if (binaryReader.ReadByte() != 0)
			{
				root = new benchLeaf();
				root.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out items, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out scores, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out labels, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out chunks, ProtocolCore.BasicTypeEnum.Binary);
			{
				var __cnt = binaryReader.ReadUInt16();
				attrs = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					attrs[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				rev = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					rev[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				lookup = new Dictionary<string, benchLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new benchLeaf(); __v.Deserialize(binaryReader);
					lookup[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				phones = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					phones[__k] = __v;
				}
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						reward = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						reward = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						reward = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new benchLeaf(); __ov.Deserialize(binaryReader);
						reward = ((byte)3, (object)__ov);
						break;
					}
					case 4:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						reward = ((byte)4, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						meta = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						meta = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						meta = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out payload);
			binaryReader.ReadValue(out extras, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
}
