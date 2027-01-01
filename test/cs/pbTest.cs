// genProto 自动生成, 请勿手动修改 | 内容指纹 8640130e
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
	/// 测试协议 注释可以用 %% 也可以用 //
	/// </summary>
	public class test : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<test>
	{
		public const int ProtoId = 1;
		public string aa;  // 唯一字段：验证只有一个成员的最小协议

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
			binaryWriter.WriteValue(aa);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out aa);
		}
	}
	/// <summary>
	/// phoneNumber info
	/// 被 person / tmap / toneof 反复引用的叶子记录，是「嵌套 record」的最小样例
	/// </summary>
	public class phoneNumber : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<phoneNumber>
	{
		public const int ProtoId = 2;
		public test number;  // 电话号码
		public int type;     // 类型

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
			if (number != null)
			{
				binaryWriter.Write((byte)1);
				number.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(type);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			if (binaryReader.ReadByte() != 0)
			{
				number = new test();
				number.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out type);
		}
	}
	/// <summary>
	/// person info
	/// 注释 tttttt33 辅导费
	/// 1111 tttttt33 辅导费
	/// </summary>
	public class person : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<person>
	{
		public const int ProtoId = 3;
		public string name;              // 名字
		public int id;                   // 错误码 其他注释辅导费
		public string email;             // fdfd tttttt33 辅导费
		public List<phoneNumber> phone;  // list of phoneNumber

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
			binaryWriter.WriteValue(id);
			binaryWriter.WriteValue(email);
			binaryWriter.WriteValue(phone);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out name);
			binaryReader.ReadValue(out id);
			binaryReader.ReadValue(out email);
			binaryReader.ReadValue(out phone, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// addressBook info
	/// 两个 list[person]：验证 record 列表，以及同类型多列表不串值
	/// </summary>
	public class addressBook : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<addressBook>
	{
		public const int ProtoId = 4;
		public List<person> person;  // 人员列表
		public List<person> other;   // 第二个人员列表（内容与上一字段独立）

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
			binaryWriter.WriteValue(person);
			binaryWriter.WriteValue(other);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out person, ProtocolCore.BasicTypeEnum.Custom);
			binaryReader.ReadValue(out other, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// 被 allType / tlistunion 复用的普通记录，字段故意做成「一复杂一简单」
	/// </summary>
	public class union : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<union>
	{
		public const int ProtoId = 5;
		public string test;  // 字符串载荷
		public int type;     // 类型标记，配合 test 判断载荷怎么解释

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
			binaryWriter.WriteValue(test);
			binaryWriter.WriteValue(type);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out test);
			binaryReader.ReadValue(out type);
		}
	}
	/// <summary>
	/// 布尔标量
	/// </summary>
	public class tbool : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tbool>
	{
		public const int ProtoId = 6;
		public bool flag;  // 真 / 假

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
			binaryWriter.WriteValue(flag);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out flag);
		}
	}
	/// <summary>
	/// int8（有符号 1 字节）
	/// </summary>
	public class tint8 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tint8>
	{
		public const int ProtoId = 7;
		public sbyte int1;  // int8 值1
		public sbyte int2;  // int8 值2（验证同类型多字段互不影响）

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// uint8（无符号 1 字节）
	/// </summary>
	public class tuint8 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tuint8>
	{
		public const int ProtoId = 8;
		public byte int1;  // uint8 值1
		public byte int2;  // uint8 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// int16（有符号 2 字节，大端）
	/// </summary>
	public class tint16 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tint16>
	{
		public const int ProtoId = 9;
		public short int1;  // int16 值1
		public short int2;  // int16 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// uint16（无符号 2 字节，大端）
	/// </summary>
	public class tuint16 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tuint16>
	{
		public const int ProtoId = 10;
		public ushort int1;  // uint16 值1
		public ushort int2;  // uint16 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// int32 ×10：连续同类型字段，验证临时变量按字段递增而不是复用
	/// </summary>
	public class tint32 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tint32>
	{
		public const int ProtoId = 11;
		public int int1;   // int32 值1
		public int int2;   // int32 值2
		public int int3;   // int32 值3
		public int int4;   // int32 值4
		public int int5;   // int32 值5
		public int int6;   // int32 值6
		public int int7;   // int32 值7
		public int int8;   // int32 值8
		public int int9;   // int32 值9
		public int int10;  // int32 值10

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
			binaryWriter.WriteValue(int3);
			binaryWriter.WriteValue(int4);
			binaryWriter.WriteValue(int5);
			binaryWriter.WriteValue(int6);
			binaryWriter.WriteValue(int7);
			binaryWriter.WriteValue(int8);
			binaryWriter.WriteValue(int9);
			binaryWriter.WriteValue(int10);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
			binaryReader.ReadValue(out int3);
			binaryReader.ReadValue(out int4);
			binaryReader.ReadValue(out int5);
			binaryReader.ReadValue(out int6);
			binaryReader.ReadValue(out int7);
			binaryReader.ReadValue(out int8);
			binaryReader.ReadValue(out int9);
			binaryReader.ReadValue(out int10);
		}
	}
	/// <summary>
	/// uint32（无符号 4 字节）
	/// </summary>
	public class tuint32 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tuint32>
	{
		public const int ProtoId = 12;
		public uint int1;  // uint32 值1
		public uint int2;  // uint32 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// int64（有符号 8 字节）
	/// </summary>
	public class tint64 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tint64>
	{
		public const int ProtoId = 13;
		public long int1;  // int64 值1
		public long int2;  // int64 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// uint64（无符号 8 字节）
	/// </summary>
	public class tuint64 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tuint64>
	{
		public const int ProtoId = 14;
		public ulong int1;  // uint64 值1
		public ulong int2;  // uint64 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// integer ×8：变长整数（zigzag），和大端定宽的 intN 是两套编码
	/// </summary>
	public class tinteger : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tinteger>
	{
		public const int ProtoId = 15;
		public long int1;  // 变长整数 值1
		public long int2;  // 变长整数 值2
		public long int3;  // 变长整数 值3
		public long int4;  // 变长整数 值4
		public long int5;  // 变长整数 值5
		public long int6;  // 变长整数 值6
		public long int7;  // 变长整数 值7
		public long int8;  // 变长整数 值8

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
			binaryWriter.WriteInteger(int1);
			binaryWriter.WriteInteger(int2);
			binaryWriter.WriteInteger(int3);
			binaryWriter.WriteInteger(int4);
			binaryWriter.WriteInteger(int5);
			binaryWriter.WriteInteger(int6);
			binaryWriter.WriteInteger(int7);
			binaryWriter.WriteInteger(int8);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			int1 = binaryReader.ReadInteger();
			int2 = binaryReader.ReadInteger();
			int3 = binaryReader.ReadInteger();
			int4 = binaryReader.ReadInteger();
			int5 = binaryReader.ReadInteger();
			int6 = binaryReader.ReadInteger();
			int7 = binaryReader.ReadInteger();
			int8 = binaryReader.ReadInteger();
		}
	}
	/// <summary>
	/// number ×10：数值类型，整数/浮点自适应，和 integer 的区别在浮点也能装
	/// </summary>
	public class tnumber : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tnumber>
	{
		public const int ProtoId = 16;
		public double int1;    // number 值1
		public double int2;    // number 值2
		public double int3;    // number 值3
		public double int4;    // number 值4
		public double int5;    // number 值5
		public double int6;    // number 值6
		public double int7;    // number 值7
		public double int8;    // number 值8
		public double float1;  // number 里存的浮点值1
		public double float2;  // number 里存的浮点值2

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
			binaryWriter.WriteNumber(int1);
			binaryWriter.WriteNumber(int2);
			binaryWriter.WriteNumber(int3);
			binaryWriter.WriteNumber(int4);
			binaryWriter.WriteNumber(int5);
			binaryWriter.WriteNumber(int6);
			binaryWriter.WriteNumber(int7);
			binaryWriter.WriteNumber(int8);
			binaryWriter.WriteNumber(float1);
			binaryWriter.WriteNumber(float2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			int1 = binaryReader.ReadNumber();
			int2 = binaryReader.ReadNumber();
			int3 = binaryReader.ReadNumber();
			int4 = binaryReader.ReadNumber();
			int5 = binaryReader.ReadNumber();
			int6 = binaryReader.ReadNumber();
			int7 = binaryReader.ReadNumber();
			int8 = binaryReader.ReadNumber();
			float1 = binaryReader.ReadNumber();
			float2 = binaryReader.ReadNumber();
		}
	}
	/// <summary>
	/// float（4 字节单精度）
	/// </summary>
	public class tfloat : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tfloat>
	{
		public const int ProtoId = 17;
		public float int1;  // 单精度 值1
		public float int2;  // 单精度 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// double（8 字节双精度）
	/// </summary>
	public class tdouble : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tdouble>
	{
		public const int ProtoId = 18;
		public double int1;  // 双精度 值1
		public double int2;  // 双精度 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// string：2 字节长度前缀 + UTF-8 字节，空串和非空都要能往返
	/// </summary>
	public class tstring : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tstring>
	{
		public const int ProtoId = 19;
		public string int1;  // 字符串 值1
		public string int2;  // 字符串 值2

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
			binaryWriter.WriteValue(int1);
			binaryWriter.WriteValue(int2);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1);
			binaryReader.ReadValue(out int2);
		}
	}
	/// <summary>
	/// list[bool]
	/// </summary>
	public class tlistbool : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistbool>
	{
		public const int ProtoId = 20;
		public List<bool> int1;  // 布尔列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Boolean);
		}
	}
	/// <summary>
	/// list[int8]
	/// </summary>
	public class tlistint8 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistint8>
	{
		public const int ProtoId = 21;
		public List<sbyte> int1;  // int8 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Int8);
		}
	}
	/// <summary>
	/// list[uint8]
	/// </summary>
	public class tlistuint8 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistuint8>
	{
		public const int ProtoId = 22;
		public List<byte> int1;  // uint8 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.UInt8);
		}
	}
	/// <summary>
	/// list[int16]
	/// </summary>
	public class tlistint16 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistint16>
	{
		public const int ProtoId = 23;
		public List<short> int1;  // int16 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Int16);
		}
	}
	/// <summary>
	/// list[uint16]
	/// </summary>
	public class tlistuint16 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistuint16>
	{
		public const int ProtoId = 24;
		public List<ushort> int1;  // uint16 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.UInt16);
		}
	}
	/// <summary>
	/// list[int32]
	/// </summary>
	public class tlistint32 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistint32>
	{
		public const int ProtoId = 25;
		public List<int> int1;  // int32 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Int32);
		}
	}
	/// <summary>
	/// list[uint32]
	/// </summary>
	public class tlistuint32 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistuint32>
	{
		public const int ProtoId = 26;
		public List<uint> int1;  // uint32 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.UInt32);
		}
	}
	/// <summary>
	/// list[int64]
	/// </summary>
	public class tlistint64 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistint64>
	{
		public const int ProtoId = 27;
		public List<long> int1;  // int64 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Int64);
		}
	}
	/// <summary>
	/// list[uint64]
	/// </summary>
	public class tlistuint64 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistuint64>
	{
		public const int ProtoId = 28;
		public List<ulong> int1;  // uint64 列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.UInt64);
		}
	}
	/// <summary>
	/// list[integer]
	/// </summary>
	public class tlistinteger : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistinteger>
	{
		public const int ProtoId = 29;
		public List<long> int1;  // 变长整数列表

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
			binaryWriter.WriteIntegerList(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			int1 = binaryReader.ReadIntegerList();
		}
	}
	/// <summary>
	/// list[number]
	/// </summary>
	public class tlistnumber : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistnumber>
	{
		public const int ProtoId = 30;
		public List<double> int1;  // number 列表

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
			binaryWriter.WriteNumberList(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			int1 = binaryReader.ReadNumberList();
		}
	}
	/// <summary>
	/// list[float]
	/// </summary>
	public class tlistfloat : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistfloat>
	{
		public const int ProtoId = 31;
		public List<float> int1;  // 单精度列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Float);
		}
	}
	/// <summary>
	/// list[double]
	/// </summary>
	public class tlistdouble : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistdouble>
	{
		public const int ProtoId = 32;
		public List<double> int1;  // 双精度列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Double);
		}
	}
	/// <summary>
	/// list[string]
	/// </summary>
	public class tliststring : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tliststring>
	{
		public const int ProtoId = 33;
		public List<string> int1;  // 字符串列表（含空串）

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.String);
		}
	}
	/// <summary>
	/// list[union]：元素是 record，验证列表嵌套记录
	/// </summary>
	public class tlistunion : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tlistunion>
	{
		public const int ProtoId = 34;
		public List<union> int1;  // union 记录列表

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
			binaryWriter.WriteValue(int1);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out int1, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// 测试所有类型数据
	/// 56 个字段一次覆盖全部标量与列表类型，主要防「某个类型少写/多写导致后面整体错位」
	/// </summary>
	public class allType : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<allType>
	{
		public const int ProtoId = 35;
		public bool flag;               // 标量 布尔
		public sbyte v8;                // 标量 有符号 8 位
		public byte uv8;                // 标量 无符号 8 位
		public short v16;               // 标量 有符号 16 位
		public ushort uv16;             // 标量 无符号 16 位
		public int v32;                 // 标量 有符号 32 位
		public uint uv32;               // 标量 无符号 32 位
		public long v64;                // 标量 有符号 64 位
		public ulong uv64;              // 标量 无符号 64 位
		public long inte8;              // 变长整数，值域同 int8
		public long uinte8;             // 变长整数，值域同 uint8
		public long inte16;             // 变长整数，值域同 int16
		public long uinte16;            // 变长整数，值域同 uint16
		public long inte32;             // 变长整数，值域同 int32
		public long uinte32;            // 变长整数，值域同 uint32
		public long inte64;             // 变长整数，值域同 int64
		public long uinte64;            // 变长整数，值域同 uint64
		public double num8;             // 数值，整数形态，值域同 int8
		public double unum8;            // 数值，整数形态，值域同 uint8
		public double num16;            // 数值，整数形态，值域同 int16
		public double unum16;           // 数值，整数形态，值域同 uint16
		public double num32;            // 数值，整数形态，值域同 int32
		public double unum32;           // 数值，整数形态，值域同 uint32
		public double num64;            // 数值，整数形态，值域同 int64
		public double unum64;           // 数值，整数形态，值域同 uint64
		public double numfloat;         // 数值，浮点形态
		public double numdouble;        // 数值，双精度浮点形态
		public float f32;               // 标量 单精度
		public double f64;              // 标量 双精度
		public string string1;          // 英文
		public string string2;          // 汉字
		public union uval;              // 嵌套 record
		public List<bool> lbool;        // bool 列表
		public List<sbyte> lint8;       // int8 列表
		public List<byte> luint8;       // uint8 列表
		public List<short> lint16;      // int16 列表
		public List<ushort> luint16;    // uint16 列表
		public List<int> lint32;        // int32 列表
		public List<uint> luint32;      // uint32 列表
		public List<long> lint64;       // int64 列表
		public List<ulong> luint64;     // uint64 列表
		public List<long> linte8;       // 变长整数列表，值域同 int8
		public List<long> linte16;      // 变长整数列表，值域同 int16
		public List<long> linte32;      // 变长整数列表，值域同 int32
		public List<long> linte64;      // 变长整数列表，值域同 int64
		public List<double> lnum8;      // 数值列表，整数形态，值域同 int8
		public List<double> lnum16;     // 数值列表，整数形态，值域同 int16
		public List<double> lnum32;     // 数值列表，整数形态，值域同 int32
		public List<double> lnum64;     // 数值列表，整数形态，值域同 int64
		public List<double> lnfloat32;  // 数值列表，浮点形态（单精度量级）
		public List<double> lnfloat64;  // 数值列表，浮点形态（双精度量级）
		public List<float> lfloat;      // 单精度列表
		public List<double> ldouble;    // 双精度列表
		public List<string> lstring;    // 字符串列表
		public List<union> lunion;      // record 列表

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
			binaryWriter.WriteValue(flag);
			binaryWriter.WriteValue(v8);
			binaryWriter.WriteValue(uv8);
			binaryWriter.WriteValue(v16);
			binaryWriter.WriteValue(uv16);
			binaryWriter.WriteValue(v32);
			binaryWriter.WriteValue(uv32);
			binaryWriter.WriteValue(v64);
			binaryWriter.WriteValue(uv64);
			binaryWriter.WriteInteger(inte8);
			binaryWriter.WriteInteger(uinte8);
			binaryWriter.WriteInteger(inte16);
			binaryWriter.WriteInteger(uinte16);
			binaryWriter.WriteInteger(inte32);
			binaryWriter.WriteInteger(uinte32);
			binaryWriter.WriteInteger(inte64);
			binaryWriter.WriteInteger(uinte64);
			binaryWriter.WriteNumber(num8);
			binaryWriter.WriteNumber(unum8);
			binaryWriter.WriteNumber(num16);
			binaryWriter.WriteNumber(unum16);
			binaryWriter.WriteNumber(num32);
			binaryWriter.WriteNumber(unum32);
			binaryWriter.WriteNumber(num64);
			binaryWriter.WriteNumber(unum64);
			binaryWriter.WriteNumber(numfloat);
			binaryWriter.WriteNumber(numdouble);
			binaryWriter.WriteValue(f32);
			binaryWriter.WriteValue(f64);
			binaryWriter.WriteValue(string1);
			binaryWriter.WriteValue(string2);
			if (uval != null)
			{
				binaryWriter.Write((byte)1);
				uval.Serialize(binaryWriter);
			}
			else
			{
				binaryWriter.Write((byte)0);
			}
			binaryWriter.WriteValue(lbool);
			binaryWriter.WriteValue(lint8);
			binaryWriter.WriteValue(luint8);
			binaryWriter.WriteValue(lint16);
			binaryWriter.WriteValue(luint16);
			binaryWriter.WriteValue(lint32);
			binaryWriter.WriteValue(luint32);
			binaryWriter.WriteValue(lint64);
			binaryWriter.WriteValue(luint64);
			binaryWriter.WriteIntegerList(linte8);
			binaryWriter.WriteIntegerList(linte16);
			binaryWriter.WriteIntegerList(linte32);
			binaryWriter.WriteIntegerList(linte64);
			binaryWriter.WriteNumberList(lnum8);
			binaryWriter.WriteNumberList(lnum16);
			binaryWriter.WriteNumberList(lnum32);
			binaryWriter.WriteNumberList(lnum64);
			binaryWriter.WriteNumberList(lnfloat32);
			binaryWriter.WriteNumberList(lnfloat64);
			binaryWriter.WriteValue(lfloat);
			binaryWriter.WriteValue(ldouble);
			binaryWriter.WriteValue(lstring);
			binaryWriter.WriteValue(lunion);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out flag);
			binaryReader.ReadValue(out v8);
			binaryReader.ReadValue(out uv8);
			binaryReader.ReadValue(out v16);
			binaryReader.ReadValue(out uv16);
			binaryReader.ReadValue(out v32);
			binaryReader.ReadValue(out uv32);
			binaryReader.ReadValue(out v64);
			binaryReader.ReadValue(out uv64);
			inte8 = binaryReader.ReadInteger();
			uinte8 = binaryReader.ReadInteger();
			inte16 = binaryReader.ReadInteger();
			uinte16 = binaryReader.ReadInteger();
			inte32 = binaryReader.ReadInteger();
			uinte32 = binaryReader.ReadInteger();
			inte64 = binaryReader.ReadInteger();
			uinte64 = binaryReader.ReadInteger();
			num8 = binaryReader.ReadNumber();
			unum8 = binaryReader.ReadNumber();
			num16 = binaryReader.ReadNumber();
			unum16 = binaryReader.ReadNumber();
			num32 = binaryReader.ReadNumber();
			unum32 = binaryReader.ReadNumber();
			num64 = binaryReader.ReadNumber();
			unum64 = binaryReader.ReadNumber();
			numfloat = binaryReader.ReadNumber();
			numdouble = binaryReader.ReadNumber();
			binaryReader.ReadValue(out f32);
			binaryReader.ReadValue(out f64);
			binaryReader.ReadValue(out string1);
			binaryReader.ReadValue(out string2);
			if (binaryReader.ReadByte() != 0)
			{
				uval = new union();
				uval.Deserialize(binaryReader);
			}
			binaryReader.ReadValue(out lbool, ProtocolCore.BasicTypeEnum.Boolean);
			binaryReader.ReadValue(out lint8, ProtocolCore.BasicTypeEnum.Int8);
			binaryReader.ReadValue(out luint8, ProtocolCore.BasicTypeEnum.UInt8);
			binaryReader.ReadValue(out lint16, ProtocolCore.BasicTypeEnum.Int16);
			binaryReader.ReadValue(out luint16, ProtocolCore.BasicTypeEnum.UInt16);
			binaryReader.ReadValue(out lint32, ProtocolCore.BasicTypeEnum.Int32);
			binaryReader.ReadValue(out luint32, ProtocolCore.BasicTypeEnum.UInt32);
			binaryReader.ReadValue(out lint64, ProtocolCore.BasicTypeEnum.Int64);
			binaryReader.ReadValue(out luint64, ProtocolCore.BasicTypeEnum.UInt64);
			linte8 = binaryReader.ReadIntegerList();
			linte16 = binaryReader.ReadIntegerList();
			linte32 = binaryReader.ReadIntegerList();
			linte64 = binaryReader.ReadIntegerList();
			lnum8 = binaryReader.ReadNumberList();
			lnum16 = binaryReader.ReadNumberList();
			lnum32 = binaryReader.ReadNumberList();
			lnum64 = binaryReader.ReadNumberList();
			lnfloat32 = binaryReader.ReadNumberList();
			lnfloat64 = binaryReader.ReadNumberList();
			binaryReader.ReadValue(out lfloat, ProtocolCore.BasicTypeEnum.Float);
			binaryReader.ReadValue(out ldouble, ProtocolCore.BasicTypeEnum.Double);
			binaryReader.ReadValue(out lstring, ProtocolCore.BasicTypeEnum.String);
			binaryReader.ReadValue(out lunion, ProtocolCore.BasicTypeEnum.Custom);
		}
	}
	/// <summary>
	/// 空协议：一个字段都没有，验证空 record 也能正常编解码
	/// </summary>
	public class testnull : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<testnull>
	{
		public const int ProtoId = 36;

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
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
		}
	}
	/// <summary>
	/// binary：原始字节串没有长度以外的解释，两种形态都要能往返
	/// </summary>
	public class tbinary : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tbinary>
	{
		public const int ProtoId = 37;
		public byte[] data;          // 单块二进制
		public List<byte[]> chunks;  // 二进制分片列表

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
			binaryWriter.WriteValue(data);
			binaryWriter.WriteValue(chunks);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out data);
			binaryReader.ReadValue(out chunks, ProtocolCore.BasicTypeEnum.Binary);
		}
	}
	/// <summary>
	/// map：三种键值组合，值既可以是标量也可以是 record
	/// </summary>
	public class tmap : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tmap>
	{
		public const int ProtoId = 38;
		public Dictionary<string, int> attrs;           // string -> int32
		public Dictionary<int, string> names;           // int32 -> string
		public Dictionary<string, phoneNumber> phones;  // string -> record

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
			binaryWriter.Write((ushort)(names?.Count ?? 0));
			if (names != null)
			{
				foreach (var __kv in names)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteValue(__kv.Value);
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
				names = new Dictionary<int, string>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					int __k; binaryReader.ReadValue(out __k);
					string __v; binaryReader.ReadValue(out __v);
					names[__k] = __v;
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
		}
	}
	/// <summary>
	/// oneof：两个互斥分支组，未选中的那组不占字节
	/// </summary>
	public class toneof : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<toneof>
	{
		public const int ProtoId = 39;
		public int reason;                       // 固定字段，用来验证 oneof 不影响前后字段偏移
		public (byte tag, object value)? item;   // 奖励一 [1=gold, 2=coupon, 3=phone]
		public (byte tag, object value)? item2;  // 奖励二 [1=gold, 2=coupon, 3=phone]
		public string tip;                       // 提示语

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
			binaryWriter.WriteValue(reason);
			if (item == null || item.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (item.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)item.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)item.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((phoneNumber)item.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			if (item2 == null || item2.Value.tag == 0)
			{
				binaryWriter.Write((byte)0);
			}
			else
			{
				switch (item2.Value.tag)
				{
					case 1:
						binaryWriter.Write((byte)1);
						binaryWriter.WriteValue((int)item2.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteValue((string)item2.Value.value);
						break;
					case 3:
						binaryWriter.Write((byte)3);
						((phoneNumber)item2.Value.value).Serialize(binaryWriter);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
			binaryWriter.WriteValue(tip);
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			binaryReader.ReadValue(out reason);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						item = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						item = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						item = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						item = ((byte)3, (object)__ov);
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
						item2 = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						item2 = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						string __ov; binaryReader.ReadValue(out __ov);
						item2 = ((byte)2, (object)__ov);
						break;
					}
					case 3:
					{
						var __ov = new phoneNumber(); __ov.Deserialize(binaryReader);
						item2 = ((byte)3, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
			binaryReader.ReadValue(out tip);
		}
	}
	/// <summary>
	/// bytes：与 binary 完全同构的原始字节串，唯一区别是长度前缀 16 位 -&gt; 32 位
	/// （上限从 65535 放宽到 4294967295），用来验证四语言对 32 位前缀的处理一致。
	/// </summary>
	public class tbytes : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tbytes>
	{
		public const int ProtoId = 60;
		public byte[] data;          // 单块原始字节，32 位长度前缀
		public List<byte[]> chunks;  // 分片列表，每个元素同样 32 位前缀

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
			binaryWriter.WriteBytes(data);
			binaryWriter.Write((ushort)(chunks?.Count ?? 0));
			if (chunks != null)
			{
				foreach (var __bi in chunks)
				{
					binaryWriter.WriteBytes(__bi);
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			data = binaryReader.ReadBytes();
			binaryReader.ReadValue(out chunks, ProtocolCore.BasicTypeEnum.Bytes);
		}
	}
	/// <summary>
	/// bytes 在复合类型里的分支：map 的 value 与 oneof 的分支。
	/// 这两处的代码路径跟单字段 / list 不同（map 的 K/V 走 encodeValue/decodeValue，
	/// oneof 走 buildOneofEncode/Decode），此前没有协议用到，等于从没被执行过。
	/// </summary>
	public class tbytesmap : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<tbytesmap>
	{
		public const int ProtoId = 61;
		public Dictionary<string, byte[]> blobs;   // key 16 位前缀 / value 32 位前缀，同一 map 内两种宽度
		public int code;                           // 固定字段，验证 oneof 不影响前后字段偏移
		public (byte tag, object value)? payload;  // 1=num, 2=blob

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
			binaryWriter.Write((ushort)(blobs?.Count ?? 0));
			if (blobs != null)
			{
				foreach (var __kv in blobs)
				{
					binaryWriter.WriteValue(__kv.Key);
					binaryWriter.WriteBytes(__kv.Value);
				}
			}
			binaryWriter.WriteValue(code);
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
						binaryWriter.WriteValue((int)payload.Value.value);
						break;
					case 2:
						binaryWriter.Write((byte)2);
						binaryWriter.WriteBytes((byte[])payload.Value.value);
						break;
					default: throw new InvalidOperationException("invalid oneof tag");
				}
			}
		}
		public void Deserialize(EndianBinaryReader binaryReader)
		{
			{
				var __cnt = binaryReader.ReadUInt16();
				blobs = new Dictionary<string, byte[]>(__cnt);
				for (var __i = 0; __i < __cnt; __i++)
				{
					string __k; binaryReader.ReadValue(out __k);
					byte[] __v = binaryReader.ReadBytes();
					blobs[__k] = __v;
				}
			}
			binaryReader.ReadValue(out code);
			{
				var __tag = binaryReader.ReadByte();
				switch (__tag)
				{
					case 0:
						payload = null;
						break;
					case 1:
					{
						int __ov; binaryReader.ReadValue(out __ov);
						payload = ((byte)1, (object)__ov);
						break;
					}
					case 2:
					{
						var __ov = binaryReader.ReadBytes();
						payload = ((byte)2, (object)__ov);
						break;
					}
					default: throw new InvalidOperationException($"invalid oneof tag: {__tag}");
				}
			}
		}
	}
}
