// genProto 自动生成, 请勿手动修改 | 内容指纹 68afb071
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
	/// 最底层的叶子记录，被 list / map / oneof 到处嵌套引用
	/// </summary>
	public class comboLeaf : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<comboLeaf>
	{
		public const int ProtoId = 41;
		public int id;      // 叶节点编号
		public string tag;  // 叶节点标签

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
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out id);
			binaryReader.ReadValue(out tag);
		}
	}
	/// <summary>
	/// 中间层节点：单条记录 + 记录列表 + 标量 map 混排
	/// </summary>
	public class comboNode : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<comboNode>
	{
		public const int ProtoId = 42;
		public comboLeaf head;                 // 头结点
		public List<comboLeaf> leaves;         // 子叶列表
		public Dictionary<string, int> index;  // 名称 -> 序号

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
			if (head != null)
			{
				binaryWriter.Write((byte)1);
				head.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(leaves);
			binaryWriter.Write((ushort)(index?.Count ?? 0));
			if (index != null)
			{
				foreach (var __kv in index)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			if (binaryReader.ReadByte() != 0)
			{
				head = new comboLeaf();
				head.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out leaves, ProtocolCore.BasicTypeEnum.Custom);
			{
				var __cnt = binaryReader.ReadUInt16();
				index = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					index[__k] = __v;
				}
			}
		}
	}
	/// <summary>
	/// 再包一层：记录里套记录，验证多层嵌套的编解码顺序
	/// </summary>
	public class comboWrap : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<comboWrap>
	{
		public const int ProtoId = 43;
		public string name;                  // 包装名
		public comboNode node;               // 内层节点
		public Dictionary<int, string> rev;  // 序号 -> 名称（与 node.index 反向）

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
			binaryWriter.WriteValue(name);
			if (node != null)
			{
				binaryWriter.Write((byte)1);
				node.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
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
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out name);
			if (binaryReader.ReadByte() != 0)
			{
				node = new comboNode();
				node.Deserialize(binaryReader);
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
		}
	}
	/// <summary>
	/// 八种标量键值组合 + 两种 record 值，验证 map 编解码对 key/value 类型都成立
	/// </summary>
	public class tMapMatrix : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tMapMatrix>
	{
		public const int ProtoId = 44;
		public Dictionary<string, int> s_i;            // string -> int32
		public Dictionary<int, string> i_s;            // int32 -> string
		public Dictionary<string, string> s_s;         // string -> string
		public Dictionary<int, int> i_i;               // int32 -> int32
		public Dictionary<long, int> i64_i;            // int64 -> int32
		public Dictionary<uint, string> u_s;           // uint32 -> string
		public Dictionary<string, byte[]> s_b;         // string -> binary
		public Dictionary<int, byte[]> i_b;            // int32 -> binary
		public Dictionary<string, phoneNumber> s_rec;  // string -> record（0_test 的）
		public Dictionary<int, comboLeaf> i_leaf;      // int32 -> record（本文件的）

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
			binaryWriter.Write((ushort)(s_i?.Count ?? 0));
			if (s_i != null)
			{
				foreach (var __kv in s_i)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(i_s?.Count ?? 0));
			if (i_s != null)
			{
				foreach (var __kv in i_s)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(s_s?.Count ?? 0));
			if (s_s != null)
			{
				foreach (var __kv in s_s)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(i_i?.Count ?? 0));
			if (i_i != null)
			{
				foreach (var __kv in i_i)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(i64_i?.Count ?? 0));
			if (i64_i != null)
			{
				foreach (var __kv in i64_i)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(u_s?.Count ?? 0));
			if (u_s != null)
			{
				foreach (var __kv in u_s)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(s_b?.Count ?? 0));
			if (s_b != null)
			{
				foreach (var __kv in s_b)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(i_b?.Count ?? 0));
			if (i_b != null)
			{
				foreach (var __kv in i_b)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(s_rec?.Count ?? 0));
			if (s_rec != null)
			{
				foreach (var __kv in s_rec)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(i_leaf?.Count ?? 0));
			if (i_leaf != null)
			{
				foreach (var __kv in i_leaf)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __cnt = binaryReader.ReadUInt16();
				s_i = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					s_i[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				i_s = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					i_s[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				s_s = new Dictionary<string, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					s_s[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				i_i = new Dictionary<int, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					i_i[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				i64_i = new Dictionary<long, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					long __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					i64_i[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				u_s = new Dictionary<uint, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					uint __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					u_s[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				s_b = new Dictionary<string, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					s_b[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				i_b = new Dictionary<int, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					i_b[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				s_rec = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					s_rec[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				i_leaf = new Dictionary<int, comboLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					var __v = new comboLeaf(); __v.Deserialize(binaryReader);
					i_leaf[__k] = __v;
				}
			}
		}
	}
	/// <summary>
	/// 每种元素类型一个字段，含标量 / 字符串 / binary / record
	/// </summary>
	public class tListMatrix : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tListMatrix>
	{
		public const int ProtoId = 45;
		public List<bool> lb;                   // bool 列表
		public List<sbyte> li8;                 // int8 列表
		public List<byte> lu8;                  // uint8 列表
		public List<short> li16;                // int16 列表
		public List<ushort> lu16;               // uint16 列表
		public List<int> li32;                  // int32 列表
		public List<uint> lu32;                 // uint32 列表
		public List<long> li64;                 // int64 列表
		public List<ulong> lu64;                // uint64 列表
		public List<long> lint;                 // 变长整数列表
		public List<double> lnum;               // number 列表
		public List<float> lflt;                // 单精度列表
		public List<double> ldbl;               // 双精度列表
		public List<string> lstr;               // 字符串列表
		public List<byte[]> lbin;               // binary 列表
		public List<union> luni;                // record 列表（0_test 的 union）
		public List<phoneNumber> lph;           // record 列表
		public List<comboLeaf> lleaf;           // record 列表（本文件的）
		public List<comboNode> lnode;           // 列表元素本身是复合记录
		public List<int> lli32_1;               // 同类型第 1 组
		public List<int> lli32_2;               // 同类型第 2 组
		public List<int> lli32_3;               // 同类型第 3 组
		public Dictionary<string, int> lmap_1;  // 同名 map 第 1 组
		public Dictionary<string, int> lmap_2;  // 同名 map 第 2 组
		public Dictionary<string, int> lmap_3;  // 同名 map 第 3 组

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
			binaryWriter.WriteValue(lb);
			binaryWriter.WriteValue(li8);
			binaryWriter.WriteValue(lu8);
			binaryWriter.WriteValue(li16);
			binaryWriter.WriteValue(lu16);
			binaryWriter.WriteValue(li32);
			binaryWriter.WriteValue(lu32);
			binaryWriter.WriteValue(li64);
			binaryWriter.WriteValue(lu64);
			binaryWriter.WriteIntegerList(lint);
			binaryWriter.WriteNumberList(lnum);
			binaryWriter.WriteValue(lflt);
			binaryWriter.WriteValue(ldbl);
			binaryWriter.WriteValue(lstr);
			binaryWriter.WriteValue(lbin);
			binaryWriter.WriteValue(luni);
			binaryWriter.WriteValue(lph);
			binaryWriter.WriteValue(lleaf);
			binaryWriter.WriteValue(lnode);
			binaryWriter.WriteValue(lli32_1);
			binaryWriter.WriteValue(lli32_2);
			binaryWriter.WriteValue(lli32_3);
			binaryWriter.Write((ushort)(lmap_1?.Count ?? 0));
			if (lmap_1 != null)
			{
				foreach (var __kv in lmap_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(lmap_2?.Count ?? 0));
			if (lmap_2 != null)
			{
				foreach (var __kv in lmap_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(lmap_3?.Count ?? 0));
			if (lmap_3 != null)
			{
				foreach (var __kv in lmap_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out lb, ProtocolCore.BasicTypeEnum.Boolean);
			binaryReader.ReadValue(out li8, ProtocolCore.BasicTypeEnum.Int8);
			binaryReader.ReadValue(out lu8, ProtocolCore.BasicTypeEnum.UInt8);
			binaryReader.ReadValue(out li16, ProtocolCore.BasicTypeEnum.Int16);
			binaryReader.ReadValue(out lu16, ProtocolCore.BasicTypeEnum.UInt16);
			binaryReader.ReadValue(out li32, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out lu32, ProtocolCore.BasicTypeEnum.UInt32);
			binaryReader.ReadValue(out li64, ProtocolCore.BasicTypeEnum.Int64);
			binaryReader.ReadValue(out lu64, ProtocolCore.BasicTypeEnum.UInt64);
			lint = binaryReader.ReadIntegerList();
			lnum = binaryReader.ReadNumberList();
			binaryReader.ReadValue(out lflt, ProtocolCore.BasicTypeEnum.Float);
			binaryReader.ReadValue(out ldbl, ProtocolCore.BasicTypeEnum.Double);
			binaryReader.ReadValue(out lstr, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out lbin, ProtocolCore.BasicTypeEnum.Binary);
			binaryReader.ReadValue(out luni, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lph, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lleaf, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lnode, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lli32_1, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out lli32_2, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out lli32_3, ProtocolCore.BasicTypeEnum.Int32);
			{
				var __cnt = binaryReader.ReadUInt16();
				lmap_1 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					lmap_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				lmap_2 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					lmap_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				lmap_3 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					lmap_3[__k] = __v;
				}
			}
		}
	}
	/// <summary>
	/// 9 种分支类型共用一个 oneof，验证 tag 派发和未选中分支不占字节
	/// </summary>
	public class tOneofMatrix : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tOneofMatrix>
	{
		public const int ProtoId = 46;
		public (byte tag, object value)? payload;  // 载荷：9 个分支里最多一个有效 [1=flag, 2=num, 3=text, 4=raw, 5=phone, 6=leaf, 7=node, 8=ids, 9=tags]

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
						binaryWriter.WriteValue((bool)payload.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((int)payload.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						binaryWriter.WriteValue((string)payload.Value.value);
						break;
					case 4:
						binaryWriter.Write((byte)4);
						binaryWriter.WriteValue((byte[])payload.Value.value);
						break;
					case 5:
						binaryWriter.Write((byte)5);
						((phoneNumber)payload.Value.value).Serialize(binaryWriter);
						break;
					case 6:
						binaryWriter.Write((byte)6);
						((comboLeaf)payload.Value.value).Serialize(binaryWriter);
						break;
					case 7:
						binaryWriter.Write((byte)7);
						((comboNode)payload.Value.value).Serialize(binaryWriter);
						break;
					case 8:
						binaryWriter.Write((byte)8);
						binaryWriter.WriteValue((List<int>)payload.Value.value);
						break;
					case 9:
						binaryWriter.Write((byte)9);
						binaryWriter.WriteValue((List<string>)payload.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						payload = null;
						break;
					case 1:
					{
						bool __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)3, (object)__ov);
						break;
					}
					case 4:
					{
						byte[] __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)4, (object)__ov);
						break;
					}
					case 5:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						payload = ((byte)5, (object)__ov);
						break;
					}
					case 6:
					{
						var __ov = new comboLeaf(); __ov.Deserialize(binaryReader);
						payload = ((byte)6, (object)__ov);
						break;
					}
					case 7:
					{
						var __ov = new comboNode(); __ov.Deserialize(binaryReader);
						payload = ((byte)7, (object)__ov);
						break;
					}
					case 8:
					{
						List<int> __ov; binaryReader.ReadValue(out __ov, ProtocolCore.BasicTypeEnum.Custom);
						payload = ((byte)8, (object)__ov);
						break;
					}
					case 9:
					{
						List<string> __ov; binaryReader.ReadValue(out __ov, ProtocolCore.BasicTypeEnum.Custom);
						payload = ((byte)9, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
		}
	}
	/// <summary>
	/// map 值 / record / oneof / 三条同类型列表混在一起，验证深层嵌套的偏移
	/// </summary>
	public class tNestDeep : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tNestDeep>
	{
		public const int ProtoId = 47;
		public Dictionary<string, comboLeaf> ms_leaf;  // string -> 叶记录
		public comboWrap wrap;                         // 三层记录嵌套
		public (byte tag, object value)? nested;       // 嵌套二选一 [1=as_node, 2=as_leaf]
		public List<comboWrap> lwrap_1;                // 复合记录列表第 1 组
		public List<comboWrap> lwrap_2;                // 复合记录列表第 2 组
		public List<comboWrap> lwrap_3;                // 复合记录列表第 3 组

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
			binaryWriter.Write((ushort)(ms_leaf?.Count ?? 0));
			if (ms_leaf != null)
			{
				foreach (var __kv in ms_leaf)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			if (wrap != null)
			{
				binaryWriter.Write((byte)1);
				wrap.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (nested == null || nested.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (nested.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						((comboNode)nested.Value.value).Serialize(binaryWriter);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						((comboLeaf)nested.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(lwrap_1);
			binaryWriter.WriteValue(lwrap_2);
			binaryWriter.WriteValue(lwrap_3);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_leaf = new Dictionary<string, comboLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new comboLeaf(); __v.Deserialize(binaryReader);
					ms_leaf[__k] = __v;
				}
			}
			if (binaryReader.ReadByte() != 0)
			{
				wrap = new comboWrap();
				wrap.Deserialize(binaryReader);
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						nested = null;
						break;
					case 1:
					{
						var __ov = new comboNode(); __ov.Deserialize(binaryReader);
						nested = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						var __ov = new comboLeaf(); __ov.Deserialize(binaryReader);
						nested = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out lwrap_1, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lwrap_2, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lwrap_3, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// 标量 / 字符串 / map / list / oneof 三轮交替，专门抓「临时变量跨字段复用」
	/// </summary>
	public class tInterleave : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tInterleave>
	{
		public const int ProtoId = 48;
		public int n1;                        // 第一轮 int32
		public string s1;                     // 第一轮 string
		public Dictionary<string, int> m1;    // 第一轮 map
		public List<int> l1;                  // 第一轮 list
		public (byte tag, object value)? o1;  // 第一轮 oneof [1=a, 2=b]
		public int n2;                        // 第二轮 int32
		public string s2;                     // 第二轮 string
		public Dictionary<string, int> m2;    // 第二轮 map
		public List<int> l2;                  // 第二轮 list
		public (byte tag, object value)? o2;  // 第二轮 oneof（与 o1 分支同名） [1=a, 2=b]
		public int n3;                        // 第三轮 int32
		public string s3;                     // 第三轮 string
		public Dictionary<string, int> m3;    // 第三轮 map
		public List<int> l3;                  // 第三轮 list
		public (byte tag, object value)? o3;  // 第三轮 oneof [1=a, 2=b]
		public byte[] b1;                     // binary 第 1 组
		public byte[] b2;                     // binary 第 2 组
		public byte[] b3;                     // binary 第 3 组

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
			binaryWriter.WriteValue(n1);
			binaryWriter.WriteValue(s1);
			binaryWriter.Write((ushort)(m1?.Count ?? 0));
			if (m1 != null)
			{
				foreach (var __kv in m1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.WriteValue(l1);
			if (o1 == null || o1.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (o1.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)o1.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)o1.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(n2);
			binaryWriter.WriteValue(s2);
			binaryWriter.Write((ushort)(m2?.Count ?? 0));
			if (m2 != null)
			{
				foreach (var __kv in m2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.WriteValue(l2);
			if (o2 == null || o2.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (o2.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)o2.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)o2.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(n3);
			binaryWriter.WriteValue(s3);
			binaryWriter.Write((ushort)(m3?.Count ?? 0));
			if (m3 != null)
			{
				foreach (var __kv in m3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.WriteValue(l3);
			if (o3 == null || o3.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (o3.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)o3.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)o3.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(b1);
			binaryWriter.WriteValue(b2);
			binaryWriter.WriteValue(b3);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out n1);
			binaryReader.ReadValue(out s1);
			{
				var __cnt = binaryReader.ReadUInt16();
				m1 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					m1[__k] = __v;
				}
			}
			binaryReader.ReadValue(out l1, ProtocolCore.BasicTypeEnum.Int32);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						o1 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						o1 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						o1 = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out n2);
			binaryReader.ReadValue(out s2);
			{
				var __cnt = binaryReader.ReadUInt16();
				m2 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					m2[__k] = __v;
				}
			}
			binaryReader.ReadValue(out l2, ProtocolCore.BasicTypeEnum.Int32);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						o2 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						o2 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						o2 = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out n3);
			binaryReader.ReadValue(out s3);
			{
				var __cnt = binaryReader.ReadUInt16();
				m3 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					m3[__k] = __v;
				}
			}
			binaryReader.ReadValue(out l3, ProtocolCore.BasicTypeEnum.Int32);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						o3 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						o3 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						o3 = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out b1);
			binaryReader.ReadValue(out b2);
			binaryReader.ReadValue(out b3);
		}
	}
	/// <summary>
	/// 相邻 oneof 中间夹标量，验证 OneofTag 与各分支临时变量在多个 oneof 之间不串
	/// </summary>
	public class tMultiOneof : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tMultiOneof>
	{
		public const int ProtoId = 49;
		public (byte tag, object value)? a;  // 1 号 oneof [1=x, 2=y]
		public int g1;                       // 分隔标量
		public (byte tag, object value)? b;  // 2 号 oneof，多一个 binary 分支 [1=x, 2=y, 3=z]
		public int g2;                       // 分隔标量
		public (byte tag, object value)? c;  // 3 号 oneof，含 record 分支 [1=x, 2=p]
		public int g3;                       // 分隔标量
		public (byte tag, object value)? d;  // 4 号 oneof，含 record 与列表分支 [1=l, 2=ids]
		public int g4;                       // 分隔标量
		public (byte tag, object value)? e;  // 5 号 oneof [1=s, 2=x]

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
			if (a == null || a.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (a.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)a.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)a.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(g1);
			if (b == null || b.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (b.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)b.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)b.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						binaryWriter.WriteValue((byte[])b.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(g2);
			if (c == null || c.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (c.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)c.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						((phoneNumber)c.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(g3);
			if (d == null || d.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (d.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						((comboLeaf)d.Value.value).Serialize(binaryWriter);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((List<int>)d.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(g4);
			if (e == null || e.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (e.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((string)e.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((int)e.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						a = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						a = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						a = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out g1);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						b = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						b = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						b = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						byte[] __ov; binaryReader.ReadValue(out __ov);
						b = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out g2);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						c = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						c = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						c = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out g3);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						d = null;
						break;
					case 1:
					{
						var __ov = new comboLeaf(); __ov.Deserialize(binaryReader);
						d = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						List<int> __ov; binaryReader.ReadValue(out __ov, ProtocolCore.BasicTypeEnum.Custom);
						d = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out g4);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						e = null;
						break;
					case 1:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						e = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						e = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
		}
	}
	/// <summary>
	/// 全部留空时的编码，验证长度前缀写 0 而不是跳过
	/// </summary>
	public class tEmptyEdge : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tEmptyEdge>
	{
		public const int ProtoId = 50;
		public Dictionary<string, int> empty_map;  // 空 map
		public List<int> empty_list;               // 空 int32 列表
		public List<string> empty_strs;            // 空字符串列表
		public byte[] empty_bin;                   // 空 binary
		public string empty_str;                   // 空字符串
		public (byte tag, object value)? none;     // 未选中的 oneof [1=x, 2=y]
		public phoneNumber empty_phone;            // 全默认值的 record
		public comboLeaf empty_leaf;               // 全默认值的 record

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
			binaryWriter.Write((ushort)(empty_map?.Count ?? 0));
			if (empty_map != null)
			{
				foreach (var __kv in empty_map)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.WriteValue(empty_list);
			binaryWriter.WriteValue(empty_strs);
			binaryWriter.WriteValue(empty_bin);
			binaryWriter.WriteValue(empty_str);
			if (none == null || none.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (none.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)none.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)none.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (empty_phone != null)
			{
				binaryWriter.Write((byte)1);
				empty_phone.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (empty_leaf != null)
			{
				binaryWriter.Write((byte)1);
				empty_leaf.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __cnt = binaryReader.ReadUInt16();
				empty_map = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					empty_map[__k] = __v;
				}
			}
			binaryReader.ReadValue(out empty_list, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out empty_strs, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out empty_bin);
			binaryReader.ReadValue(out empty_str);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						none = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						none = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						none = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			if (binaryReader.ReadByte() != 0)
			{
				empty_phone = new phoneNumber();
				empty_phone.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				empty_leaf = new comboLeaf();
				empty_leaf.Deserialize(binaryReader);
			}
		}
	}
	/// <summary>
	/// 三组同类型字段挨在一起，验证同名类型的临时变量按组递增
	/// </summary>
	public class tScalarRun : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tScalarRun>
	{
		public const int ProtoId = 51;
		public int a1;                      // int32 第 1 组
		public int a2;                      // int32 第 2 组
		public int a3;                      // int32 第 3 组
		public string b1;                   // string 第 1 组
		public string b2;                   // string 第 2 组
		public string b3;                   // string 第 3 组
		public Dictionary<string, int> c1;  // map 第 1 组
		public Dictionary<string, int> c2;  // map 第 2 组
		public Dictionary<string, int> c3;  // map 第 3 组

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
			binaryWriter.WriteValue(b1);
			binaryWriter.WriteValue(b2);
			binaryWriter.WriteValue(b3);
			binaryWriter.Write((ushort)(c1?.Count ?? 0));
			if (c1 != null)
			{
				foreach (var __kv in c1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(c2?.Count ?? 0));
			if (c2 != null)
			{
				foreach (var __kv in c2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(c3?.Count ?? 0));
			if (c3 != null)
			{
				foreach (var __kv in c3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out a1);
			binaryReader.ReadValue(out a2);
			binaryReader.ReadValue(out a3);
			binaryReader.ReadValue(out b1);
			binaryReader.ReadValue(out b2);
			binaryReader.ReadValue(out b3);
			{
				var __cnt = binaryReader.ReadUInt16();
				c1 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					c1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				c2 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					c2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				c3 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					c3[__k] = __v;
				}
			}
		}
	}
	/// <summary>
	/// --- [TEST-VAR] tRepeatAll - 必须放在本文件最后 ------------------------------
	/// 同一个协议里每种类型至少出现 3 次（相邻 + 隔开），专门压生成代码的索引计数器：
	/// Len1/Len2…、LeftBin3/4…、V1/V2…、MapBin…
	/// 下面的分组注释就是这些字段的说明：每组都表示「同一类型重复 N 次」。
	/// </summary>
	public class tRepeatAll : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tRepeatAll>
	{
		public const int ProtoId = 52;
		public bool b1;
		public bool b2;
		public bool b3;
		public int i32_1;
		public int i32_2;
		public int i32_3;
		public string gap_a;                     // 分隔字段
		public int i32_4;
		public sbyte i8_1;
		public sbyte i8_2;
		public byte u8_1;
		public sbyte i8_3;
		public byte u8_2;
		public byte u8_3;
		public short i16_1;
		public short i16_2;
		public short i16_3;
		public ushort u16_1;
		public string gap_b;                     // 分隔字段
		public ushort u16_2;
		public ushort u16_3;
		public int i32_5;
		public int i32_6;
		public int i32_7;
		public uint u32_1;
		public uint u32_2;
		public uint u32_3;
		public long i64_1;
		public long i64_2;
		public string gap_c;                     // 分隔字段
		public long i64_3;
		public ulong u64_1;
		public ulong u64_2;
		public ulong u64_3;
		public long inte_1;
		public long inte_2;
		public long inte_3;
		public double num_1;
		public string gap_d;                     // 分隔字段
		public double num_2;
		public double num_3;
		public float flt_1;
		public float flt_2;
		public float flt_3;
		public double dbl_1;
		public double dbl_2;
		public double dbl_3;
		public string str_1;
		public string str_2;
		public string str_3;
		public int gap_e;                        // 分隔字段
		public string str_4;
		public byte[] bin_1;
		public byte[] bin_2;
		public byte[] bin_3;
		public union uni_1;
		public union uni_2;
		public union uni_3;
		public List<int> li32_1;
		public List<int> li32_2;
		public List<int> li32_3;
		public List<string> lstr_1;
		public int gap_f;                        // 分隔字段
		public List<string> lstr_2;
		public List<string> lstr_3;
		public List<byte[]> lbin_1;
		public List<byte[]> lbin_2;
		public List<byte[]> lbin_3;
		public List<bool> lbool_1;
		public List<bool> lbool_2;
		public List<bool> lbool_3;
		public List<long> lint_1;
		public List<long> lint_2;
		public List<long> lint_3;
		public List<double> lnum_1;
		public List<double> lnum_2;
		public List<double> lnum_3;
		public List<phoneNumber> lph_1;
		public List<phoneNumber> lph_2;
		public string gap_g;                     // 分隔字段
		public List<phoneNumber> lph_3;
		public List<comboLeaf> lleaf_1;
		public List<comboLeaf> lleaf_2;
		public List<comboLeaf> lleaf_3;
		public Dictionary<string, int> ms_i_1;
		public Dictionary<string, int> ms_i_2;
		public Dictionary<string, int> ms_i_3;
		public Dictionary<int, string> mi_s_1;
		public int gap_h;                        // 分隔字段
		public Dictionary<int, string> mi_s_2;
		public Dictionary<int, string> mi_s_3;
		public Dictionary<string, string> ms_s_1;
		public Dictionary<string, string> ms_s_2;
		public Dictionary<string, string> ms_s_3;
		public Dictionary<int, int> mi_i_1;
		public Dictionary<int, int> mi_i_2;
		public Dictionary<int, int> mi_i_3;
		public Dictionary<string, byte[]> ms_b_1;
		public Dictionary<string, byte[]> ms_b_2;
		public Dictionary<string, byte[]> ms_b_3;
		public Dictionary<int, byte[]> mi_b_1;
		public Dictionary<int, byte[]> mi_b_2;
		public Dictionary<int, byte[]> mi_b_3;
		public Dictionary<string, phoneNumber> ms_p_1;
		public Dictionary<string, phoneNumber> ms_p_2;
		public Dictionary<string, phoneNumber> ms_p_3;
		public Dictionary<int, comboLeaf> mi_l_1;
		public Dictionary<int, comboLeaf> mi_l_2;
		public Dictionary<int, comboLeaf> mi_l_3;
		public (byte tag, object value)? pick1;  // 注释pick1 [1=gold, 2=coupon, 3=voucher]
		public int gap_i;                        // 分隔字段
		public (byte tag, object value)? pick2;  // 奖励二（与 pick1 分支名重复） [1=gold, 2=coupon, 3=phone]
		public string gap_j;                     // 分隔字段
		public (byte tag, object value)? pick3;  // 奖励三 [1=gold, 2=leaf, 3=ids]
		public phoneNumber ph_1;
		public phoneNumber ph_2;
		public string gap_k;                     // 分隔字段
		public phoneNumber ph_3;
		public comboLeaf leaf_1;
		public comboLeaf leaf_2;
		public comboLeaf leaf_3;
		public comboNode node_1;
		public comboNode node_2;
		public comboNode node_3;
		public comboWrap wrap_1;
		public comboWrap wrap_2;
		public comboWrap wrap_3;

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
			binaryWriter.WriteValue(b1);
			binaryWriter.WriteValue(b2);
			binaryWriter.WriteValue(b3);
			binaryWriter.WriteValue(i32_1);
			binaryWriter.WriteValue(i32_2);
			binaryWriter.WriteValue(i32_3);
			binaryWriter.WriteValue(gap_a);
			binaryWriter.WriteValue(i32_4);
			binaryWriter.WriteValue(i8_1);
			binaryWriter.WriteValue(i8_2);
			binaryWriter.WriteValue(u8_1);
			binaryWriter.WriteValue(i8_3);
			binaryWriter.WriteValue(u8_2);
			binaryWriter.WriteValue(u8_3);
			binaryWriter.WriteValue(i16_1);
			binaryWriter.WriteValue(i16_2);
			binaryWriter.WriteValue(i16_3);
			binaryWriter.WriteValue(u16_1);
			binaryWriter.WriteValue(gap_b);
			binaryWriter.WriteValue(u16_2);
			binaryWriter.WriteValue(u16_3);
			binaryWriter.WriteValue(i32_5);
			binaryWriter.WriteValue(i32_6);
			binaryWriter.WriteValue(i32_7);
			binaryWriter.WriteValue(u32_1);
			binaryWriter.WriteValue(u32_2);
			binaryWriter.WriteValue(u32_3);
			binaryWriter.WriteValue(i64_1);
			binaryWriter.WriteValue(i64_2);
			binaryWriter.WriteValue(gap_c);
			binaryWriter.WriteValue(i64_3);
			binaryWriter.WriteValue(u64_1);
			binaryWriter.WriteValue(u64_2);
			binaryWriter.WriteValue(u64_3);
			binaryWriter.WriteInteger(inte_1);
			binaryWriter.WriteInteger(inte_2);
			binaryWriter.WriteInteger(inte_3);
			binaryWriter.WriteNumber(num_1);
			binaryWriter.WriteValue(gap_d);
			binaryWriter.WriteNumber(num_2);
			binaryWriter.WriteNumber(num_3);
			binaryWriter.WriteValue(flt_1);
			binaryWriter.WriteValue(flt_2);
			binaryWriter.WriteValue(flt_3);
			binaryWriter.WriteValue(dbl_1);
			binaryWriter.WriteValue(dbl_2);
			binaryWriter.WriteValue(dbl_3);
			binaryWriter.WriteValue(str_1);
			binaryWriter.WriteValue(str_2);
			binaryWriter.WriteValue(str_3);
			binaryWriter.WriteValue(gap_e);
			binaryWriter.WriteValue(str_4);
			binaryWriter.WriteValue(bin_1);
			binaryWriter.WriteValue(bin_2);
			binaryWriter.WriteValue(bin_3);
			if (uni_1 != null)
			{
				binaryWriter.Write((byte)1);
				uni_1.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (uni_2 != null)
			{
				binaryWriter.Write((byte)1);
				uni_2.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (uni_3 != null)
			{
				binaryWriter.Write((byte)1);
				uni_3.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(li32_1);
			binaryWriter.WriteValue(li32_2);
			binaryWriter.WriteValue(li32_3);
			binaryWriter.WriteValue(lstr_1);
			binaryWriter.WriteValue(gap_f);
			binaryWriter.WriteValue(lstr_2);
			binaryWriter.WriteValue(lstr_3);
			binaryWriter.WriteValue(lbin_1);
			binaryWriter.WriteValue(lbin_2);
			binaryWriter.WriteValue(lbin_3);
			binaryWriter.WriteValue(lbool_1);
			binaryWriter.WriteValue(lbool_2);
			binaryWriter.WriteValue(lbool_3);
			binaryWriter.WriteIntegerList(lint_1);
			binaryWriter.WriteIntegerList(lint_2);
			binaryWriter.WriteIntegerList(lint_3);
			binaryWriter.WriteNumberList(lnum_1);
			binaryWriter.WriteNumberList(lnum_2);
			binaryWriter.WriteNumberList(lnum_3);
			binaryWriter.WriteValue(lph_1);
			binaryWriter.WriteValue(lph_2);
			binaryWriter.WriteValue(gap_g);
			binaryWriter.WriteValue(lph_3);
			binaryWriter.WriteValue(lleaf_1);
			binaryWriter.WriteValue(lleaf_2);
			binaryWriter.WriteValue(lleaf_3);
			binaryWriter.Write((ushort)(ms_i_1?.Count ?? 0));
			if (ms_i_1 != null)
			{
				foreach (var __kv in ms_i_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_i_2?.Count ?? 0));
			if (ms_i_2 != null)
			{
				foreach (var __kv in ms_i_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_i_3?.Count ?? 0));
			if (ms_i_3 != null)
			{
				foreach (var __kv in ms_i_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_s_1?.Count ?? 0));
			if (mi_s_1 != null)
			{
				foreach (var __kv in mi_s_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.WriteValue(gap_h);
			binaryWriter.Write((ushort)(mi_s_2?.Count ?? 0));
			if (mi_s_2 != null)
			{
				foreach (var __kv in mi_s_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_s_3?.Count ?? 0));
			if (mi_s_3 != null)
			{
				foreach (var __kv in mi_s_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_s_1?.Count ?? 0));
			if (ms_s_1 != null)
			{
				foreach (var __kv in ms_s_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_s_2?.Count ?? 0));
			if (ms_s_2 != null)
			{
				foreach (var __kv in ms_s_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_s_3?.Count ?? 0));
			if (ms_s_3 != null)
			{
				foreach (var __kv in ms_s_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_i_1?.Count ?? 0));
			if (mi_i_1 != null)
			{
				foreach (var __kv in mi_i_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_i_2?.Count ?? 0));
			if (mi_i_2 != null)
			{
				foreach (var __kv in mi_i_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_i_3?.Count ?? 0));
			if (mi_i_3 != null)
			{
				foreach (var __kv in mi_i_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_b_1?.Count ?? 0));
			if (ms_b_1 != null)
			{
				foreach (var __kv in ms_b_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_b_2?.Count ?? 0));
			if (ms_b_2 != null)
			{
				foreach (var __kv in ms_b_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_b_3?.Count ?? 0));
			if (ms_b_3 != null)
			{
				foreach (var __kv in ms_b_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_b_1?.Count ?? 0));
			if (mi_b_1 != null)
			{
				foreach (var __kv in mi_b_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_b_2?.Count ?? 0));
			if (mi_b_2 != null)
			{
				foreach (var __kv in mi_b_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(mi_b_3?.Count ?? 0));
			if (mi_b_3 != null)
			{
				foreach (var __kv in mi_b_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
				}
			}
			binaryWriter.Write((ushort)(ms_p_1?.Count ?? 0));
			if (ms_p_1 != null)
			{
				foreach (var __kv in ms_p_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(ms_p_2?.Count ?? 0));
			if (ms_p_2 != null)
			{
				foreach (var __kv in ms_p_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(ms_p_3?.Count ?? 0));
			if (ms_p_3 != null)
			{
				foreach (var __kv in ms_p_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(mi_l_1?.Count ?? 0));
			if (mi_l_1 != null)
			{
				foreach (var __kv in mi_l_1)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(mi_l_2?.Count ?? 0));
			if (mi_l_2 != null)
			{
				foreach (var __kv in mi_l_2)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			binaryWriter.Write((ushort)(mi_l_3?.Count ?? 0));
			if (mi_l_3 != null)
			{
				foreach (var __kv in mi_l_3)
				{
					binaryWriter.WriteValue(__kv.Key);
					__kv.Value.Serialize(binaryWriter);
				}
			}
			if (pick1 == null || pick1.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (pick1.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)pick1.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)pick1.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						binaryWriter.WriteValue((byte[])pick1.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(gap_i);
			if (pick2 == null || pick2.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (pick2.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)pick2.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)pick2.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((phoneNumber)pick2.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(gap_j);
			if (pick3 == null || pick3.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (pick3.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)pick3.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						((comboLeaf)pick3.Value.value).Serialize(binaryWriter);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						binaryWriter.WriteValue((List<int>)pick3.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (ph_1 != null)
			{
				binaryWriter.Write((byte)1);
				ph_1.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (ph_2 != null)
			{
				binaryWriter.Write((byte)1);
				ph_2.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(gap_k);
			if (ph_3 != null)
			{
				binaryWriter.Write((byte)1);
				ph_3.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (leaf_1 != null)
			{
				binaryWriter.Write((byte)1);
				leaf_1.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (leaf_2 != null)
			{
				binaryWriter.Write((byte)1);
				leaf_2.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (leaf_3 != null)
			{
				binaryWriter.Write((byte)1);
				leaf_3.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (node_1 != null)
			{
				binaryWriter.Write((byte)1);
				node_1.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (node_2 != null)
			{
				binaryWriter.Write((byte)1);
				node_2.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (node_3 != null)
			{
				binaryWriter.Write((byte)1);
				node_3.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (wrap_1 != null)
			{
				binaryWriter.Write((byte)1);
				wrap_1.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (wrap_2 != null)
			{
				binaryWriter.Write((byte)1);
				wrap_2.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			if (wrap_3 != null)
			{
				binaryWriter.Write((byte)1);
				wrap_3.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out b1);
			binaryReader.ReadValue(out b2);
			binaryReader.ReadValue(out b3);
			binaryReader.ReadValue(out i32_1);
			binaryReader.ReadValue(out i32_2);
			binaryReader.ReadValue(out i32_3);
			binaryReader.ReadValue(out gap_a);
			binaryReader.ReadValue(out i32_4);
			binaryReader.ReadValue(out i8_1);
			binaryReader.ReadValue(out i8_2);
			binaryReader.ReadValue(out u8_1);
			binaryReader.ReadValue(out i8_3);
			binaryReader.ReadValue(out u8_2);
			binaryReader.ReadValue(out u8_3);
			binaryReader.ReadValue(out i16_1);
			binaryReader.ReadValue(out i16_2);
			binaryReader.ReadValue(out i16_3);
			binaryReader.ReadValue(out u16_1);
			binaryReader.ReadValue(out gap_b);
			binaryReader.ReadValue(out u16_2);
			binaryReader.ReadValue(out u16_3);
			binaryReader.ReadValue(out i32_5);
			binaryReader.ReadValue(out i32_6);
			binaryReader.ReadValue(out i32_7);
			binaryReader.ReadValue(out u32_1);
			binaryReader.ReadValue(out u32_2);
			binaryReader.ReadValue(out u32_3);
			binaryReader.ReadValue(out i64_1);
			binaryReader.ReadValue(out i64_2);
			binaryReader.ReadValue(out gap_c);
			binaryReader.ReadValue(out i64_3);
			binaryReader.ReadValue(out u64_1);
			binaryReader.ReadValue(out u64_2);
			binaryReader.ReadValue(out u64_3);
			inte_1 = binaryReader.ReadInteger();
			inte_2 = binaryReader.ReadInteger();
			inte_3 = binaryReader.ReadInteger();
			num_1 = binaryReader.ReadNumber();
			binaryReader.ReadValue(out gap_d);
			num_2 = binaryReader.ReadNumber();
			num_3 = binaryReader.ReadNumber();
			binaryReader.ReadValue(out flt_1);
			binaryReader.ReadValue(out flt_2);
			binaryReader.ReadValue(out flt_3);
			binaryReader.ReadValue(out dbl_1);
			binaryReader.ReadValue(out dbl_2);
			binaryReader.ReadValue(out dbl_3);
			binaryReader.ReadValue(out str_1);
			binaryReader.ReadValue(out str_2);
			binaryReader.ReadValue(out str_3);
			binaryReader.ReadValue(out gap_e);
			binaryReader.ReadValue(out str_4);
			binaryReader.ReadValue(out bin_1);
			binaryReader.ReadValue(out bin_2);
			binaryReader.ReadValue(out bin_3);
			if (binaryReader.ReadByte() != 0)
			{
				uni_1 = new union();
				uni_1.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				uni_2 = new union();
				uni_2.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				uni_3 = new union();
				uni_3.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out li32_1, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out li32_2, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out li32_3, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out lstr_1, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out gap_f);
			binaryReader.ReadValue(out lstr_2, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out lstr_3, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out lbin_1, ProtocolCore.BasicTypeEnum.Binary);
			binaryReader.ReadValue(out lbin_2, ProtocolCore.BasicTypeEnum.Binary);
			binaryReader.ReadValue(out lbin_3, ProtocolCore.BasicTypeEnum.Binary);
			binaryReader.ReadValue(out lbool_1, ProtocolCore.BasicTypeEnum.Boolean);
			binaryReader.ReadValue(out lbool_2, ProtocolCore.BasicTypeEnum.Boolean);
			binaryReader.ReadValue(out lbool_3, ProtocolCore.BasicTypeEnum.Boolean);
			lint_1 = binaryReader.ReadIntegerList();
			lint_2 = binaryReader.ReadIntegerList();
			lint_3 = binaryReader.ReadIntegerList();
			lnum_1 = binaryReader.ReadNumberList();
			lnum_2 = binaryReader.ReadNumberList();
			lnum_3 = binaryReader.ReadNumberList();
			binaryReader.ReadValue(out lph_1, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lph_2, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out gap_g);
			binaryReader.ReadValue(out lph_3, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lleaf_1, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lleaf_2, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out lleaf_3, ProtocolCore.BasicTypeEnum.Custom);
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_i_1 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					ms_i_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_i_2 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					ms_i_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_i_3 = new Dictionary<string, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					ms_i_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_s_1 = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					mi_s_1[__k] = __v;
				}
			}
			binaryReader.ReadValue(out gap_h);
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_s_2 = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					mi_s_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_s_3 = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					mi_s_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_s_1 = new Dictionary<string, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					ms_s_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_s_2 = new Dictionary<string, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					ms_s_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_s_3 = new Dictionary<string, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					ms_s_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_i_1 = new Dictionary<int, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					mi_i_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_i_2 = new Dictionary<int, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					mi_i_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_i_3 = new Dictionary<int, int>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					int __v; binaryReader.ReadValue(out __v);
					mi_i_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_b_1 = new Dictionary<string, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					ms_b_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_b_2 = new Dictionary<string, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					ms_b_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_b_3 = new Dictionary<string, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					ms_b_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_b_1 = new Dictionary<int, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					mi_b_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_b_2 = new Dictionary<int, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					mi_b_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_b_3 = new Dictionary<int, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					byte[] __v; binaryReader.ReadValue(out __v);
					mi_b_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_p_1 = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					ms_p_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_p_2 = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					ms_p_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				ms_p_3 = new Dictionary<string, phoneNumber>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					var __v = new phoneNumber(); __v.Deserialize(binaryReader);
					ms_p_3[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_l_1 = new Dictionary<int, comboLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					var __v = new comboLeaf(); __v.Deserialize(binaryReader);
					mi_l_1[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_l_2 = new Dictionary<int, comboLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					var __v = new comboLeaf(); __v.Deserialize(binaryReader);
					mi_l_2[__k] = __v;
				}
			}
			{
				var __cnt = binaryReader.ReadUInt16();
				mi_l_3 = new Dictionary<int, comboLeaf>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					var __v = new comboLeaf(); __v.Deserialize(binaryReader);
					mi_l_3[__k] = __v;
				}
			}
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						pick1 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						pick1 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						pick1 = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						byte[] __ov; binaryReader.ReadValue(out __ov);
						pick1 = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out gap_i);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						pick2 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						pick2 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						pick2 = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						pick2 = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out gap_j);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						pick3 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						pick3 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						var __ov = new comboLeaf(); __ov.Deserialize(binaryReader);
						pick3 = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						List<int> __ov; binaryReader.ReadValue(out __ov, ProtocolCore.BasicTypeEnum.Custom);
						pick3 = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			if (binaryReader.ReadByte() != 0)
			{
				ph_1 = new phoneNumber();
				ph_1.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				ph_2 = new phoneNumber();
				ph_2.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out gap_k);
			if (binaryReader.ReadByte() != 0)
			{
				ph_3 = new phoneNumber();
				ph_3.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				leaf_1 = new comboLeaf();
				leaf_1.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				leaf_2 = new comboLeaf();
				leaf_2.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				leaf_3 = new comboLeaf();
				leaf_3.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				node_1 = new comboNode();
				node_1.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				node_2 = new comboNode();
				node_2.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				node_3 = new comboNode();
				node_3.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				wrap_1 = new comboWrap();
				wrap_1.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				wrap_2 = new comboWrap();
				wrap_2.Deserialize(binaryReader);
			}
			if (binaryReader.ReadByte() != 0)
			{
				wrap_3 = new comboWrap();
				wrap_3.Deserialize(binaryReader);
			}
		}
	}
}
