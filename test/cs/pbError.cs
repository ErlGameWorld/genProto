// genProto 自动生成, 请勿手动修改 | 内容指纹 4456fc66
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
	/// person info
	/// 注释 tttttt33 辅导费
	/// 1111 tttttt33 辅导费
	/// </summary>
	public class person1 : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<person1>
	{
		public const int ProtoId = 40;
		public string name;              // 名字
		public int id;                   // 错误码 其他注释辅导费
		public string email;             // tttttt33 辅导费
		public List<phoneNumber> phone;  // list of phoneNumber，来自 0_test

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
}
