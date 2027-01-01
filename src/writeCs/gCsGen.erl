-module(gCsGen).

-export([
   genCs/4
]).

protoHeader() ->
<<(genProto:buildStamp(<<"//">>))/binary, "#pragma warning disable CS8981 // mpdf message names are lowercase by convention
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
    public static class ProtocolCore
    {
        public interface ISerialize
        {
            void Serialize(EndianBinaryWriter binaryWriter);
            byte[] Serialize();
        }

        public interface IDeserialize<T>
        {
            void Deserialize(EndianBinaryReader binaryReader);
            void Deserialize(byte[] data);
        }

        public enum BasicTypeEnum
        {
            Custom = 0x00,
            Boolean = 0x01,
            Int8 = 0x02,
            UInt8 = 0x03,
            UInt16 = 0x04,
            Int16 = 0x05,
            Int32 = 0x06,
            UInt32 = 0x07,
            Int64 = 0x08,
            UInt64 = 0x09,
            Float = 0x10,
            Double = 0x11,
            String = 0x12,
            Binary = 0x13,
            Bytes = 0x14,
        }

        public static BasicTypeEnum JudgeType<T>(T value)
        {
            return value switch
            {
                bool => BasicTypeEnum.Boolean,
                byte => BasicTypeEnum.Int8,
                sbyte => BasicTypeEnum.UInt8,
                ushort => BasicTypeEnum.UInt16,
                short => BasicTypeEnum.Int16,
                int => BasicTypeEnum.Int32,
                uint => BasicTypeEnum.UInt32,
                long => BasicTypeEnum.Int64,
                ulong => BasicTypeEnum.UInt64,
                float => BasicTypeEnum.Float,
                double => BasicTypeEnum.Double,
                string => BasicTypeEnum.String,
                _ => BasicTypeEnum.Custom,
            };
        }

        // integer: tag (8/16/32/64) + fixed-width payload, the same layout as Erl/TS/Lua.
        // Writing it as a bare int64 would make C# the only language without the tag.
        public static void WriteInteger(this EndianBinaryWriter binaryWriter, long value)
        {
            if (value >= sbyte.MinValue && value <= sbyte.MaxValue)
            {
                binaryWriter.Write((byte)8);
                binaryWriter.Write((sbyte)value);
            }
            else if (value >= short.MinValue && value <= short.MaxValue)
            {
                binaryWriter.Write((byte)16);
                binaryWriter.Write((short)value);
            }
            else if (value >= int.MinValue && value <= int.MaxValue)
            {
                binaryWriter.Write((byte)32);
                binaryWriter.Write((int)value);
            }
            else
            {
                binaryWriter.Write((byte)64);
                binaryWriter.Write(value);
            }
        }

        public static long ReadInteger(this EndianBinaryReader binaryReader)
        {
            switch (binaryReader.ReadByte())
            {
                case 8: return binaryReader.ReadSByte();
                case 16: return binaryReader.ReadInt16();
                case 32: return binaryReader.ReadInt32();
                case 64: return binaryReader.ReadInt64();
                default: throw new InvalidOperationException(\"invalid integer tag\");
            }
        }

        // number: whole values inside int64 reuse the integer layout, others pick float32
        // only when the value survives the round-trip, otherwise double
        public static void WriteNumber(this EndianBinaryWriter binaryWriter, double value)
        {
            if (Math.Floor(value) == value && value >= -9223372036854775808.0 && value < 9223372036854775808.0)
            {
                binaryWriter.WriteInteger((long)value);
            }
            else if ((float)value == value)
            {
                binaryWriter.Write((byte)33);
                binaryWriter.Write((float)value);
            }
            else
            {
                binaryWriter.Write((byte)65);
                binaryWriter.Write(value);
            }
        }

        public static double ReadNumber(this EndianBinaryReader binaryReader)
        {
            switch (binaryReader.ReadByte())
            {
                case 8: return binaryReader.ReadSByte();
                case 16: return binaryReader.ReadInt16();
                case 32: return binaryReader.ReadInt32();
                case 64: return binaryReader.ReadInt64();
                case 33: return binaryReader.ReadSingle();
                case 65: return binaryReader.ReadDouble();
                default: throw new InvalidOperationException(\"invalid number tag\");
            }
        }

        public static void WriteIntegerList(this EndianBinaryWriter binaryWriter, List<long> list)
        {
            var length = (ushort)(list?.Count ?? 0);
            binaryWriter.Write(length);
            if (list == null) return;
            for (var idx = 0; idx < length; idx++)
            {
                binaryWriter.WriteInteger(list[idx]);
            }
        }

        public static List<long> ReadIntegerList(this EndianBinaryReader binaryReader)
        {
            var length = binaryReader.ReadUInt16();
            var list = new List<long>(length);
            for (var idx = 0; idx < length; idx++)
            {
                list.Add(binaryReader.ReadInteger());
            }
            return list;
        }

        public static void WriteNumberList(this EndianBinaryWriter binaryWriter, List<double> list)
        {
            var length = (ushort)(list?.Count ?? 0);
            binaryWriter.Write(length);
            if (list == null) return;
            for (var idx = 0; idx < length; idx++)
            {
                binaryWriter.WriteNumber(list[idx]);
            }
        }

        public static List<double> ReadNumberList(this EndianBinaryReader binaryReader)
        {
            var length = binaryReader.ReadUInt16();
            var list = new List<double>(length);
            for (var idx = 0; idx < length; idx++)
            {
                list.Add(binaryReader.ReadNumber());
            }
            return list;
        }

        public static void WriteValue<T>(this EndianBinaryWriter binaryWriter, T value)
        {
            if (value == null)
            {
                // null string / byte[] still needs its length prefix, otherwise the reader
                // consumes the next field's bytes and everything after it is shifted
                binaryWriter.Write((ushort)0);
                return;
            }

            switch (value)
            {
                case bool boolValue:
                    binaryWriter.Write(boolValue);
                    break;
                case byte byteValue:
                    binaryWriter.Write(byteValue);
                    break;
                case sbyte sbyteValue:
                    binaryWriter.Write(sbyteValue);
                    break;
                case ushort ushortValue:
                    binaryWriter.Write(ushortValue);
                    break;
                case short shortValue:
                    binaryWriter.Write(shortValue);
                    break;
                case int intValue:
                    binaryWriter.Write(intValue);
                    break;
                case uint uintValue:
                    binaryWriter.Write(uintValue);
                    break;
                case long longValue:
                    binaryWriter.Write(longValue);
                    break;
                case ulong ulongValue:
                    binaryWriter.Write(ulongValue);
                    break;
                case float floatValue:
                    binaryWriter.Write(floatValue);
                    break;
                case double doubleValue:
                    binaryWriter.Write(doubleValue);
                    break;
                case string stringValue:
                    var bytesLength = (ushort)binaryWriter.Encoding.GetByteCount(stringValue);
                    binaryWriter.Write(bytesLength);
                    var bytes = binaryWriter.Encoding.GetBytes(stringValue);
                    binaryWriter.Write(bytes);
                    break;
                case byte[] binaryValue:
                    var binLen = (ushort)(binaryValue?.Length ?? 0);
                    binaryWriter.Write(binLen);
                    if (binaryValue != null && binLen > 0)
                    {
                        binaryWriter.Write(binaryValue);
                    }
                    break;
                default:
                {
                    switch (value)
                    {
                        case IList listValue:
                            binaryWriter.WriteList(listValue);
                            break;
                        case ISerialize serialize:
                            serialize.Serialize(binaryWriter);
                            break;
                        default:
                            if (value != null)
                            {
                                throw new InvalidOperationException($\"unexpect type: {value.GetType().FullName}\");
                            }

                            break;
                    }
                    break;
                }
            }
        }

        /// <summary>A null List must still write the length prefix, otherwise ReadValue&lt;T&gt;(out List&lt;T&gt;) reads past it
        /// and every following field is shifted (this happens whenever a leaf node has no children).</summary>
        public static void WriteValue<T>(this EndianBinaryWriter binaryWriter, List<T> value)
        {
            binaryWriter.WriteList(value);
        }


        public static void WriteList(this EndianBinaryWriter binaryWriter, IList list)
        {
            var length = (ushort)(list?.Count ?? 0);
            binaryWriter.Write(length);

            if (list == null) return;
            for (var idx = 0; idx < length; idx++)
            {
                var value = list[idx];
                binaryWriter.WriteValue(value);
            }
        }

        /// <summary>bytes: same payload as Binary, only the length prefix is 32-bit (max 2^32-1).
        /// A null array writes a zero length, so the reader stays aligned.</summary>
        public static void WriteBytes(this EndianBinaryWriter binaryWriter, byte[] value)
        {
            var length = (uint)(value?.Length ?? 0);
            binaryWriter.Write(length);
            if (value != null && length > 0)
            {
                binaryWriter.Write(value);
            }
        }

        public static byte[] ReadBytes(this EndianBinaryReader binaryReader)
        {
            var length = (int)binaryReader.ReadUInt32();
            return binaryReader.ReadBytes(length);
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out bool value)
        {
            value = binaryReader.ReadBoolean();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out sbyte value)
        {
            value = binaryReader.ReadSByte();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out byte value)
        {
            value = binaryReader.ReadByte();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out ushort value)
        {
            value = binaryReader.ReadUInt16();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out short value)
        {
            value = binaryReader.ReadInt16();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out int value)
        {
            value = binaryReader.ReadInt32();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out uint value)
        {
            value = binaryReader.ReadUInt32();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out long value)
        {
            value = binaryReader.ReadInt64();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out ulong value)
        {
            value = binaryReader.ReadUInt64();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out float value)
        {
            value = binaryReader.ReadSingle();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out double value)
        {
            value = binaryReader.ReadDouble();
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out string value)
        {
            var bytesLength = binaryReader.ReadUInt16();
            var bytes = binaryReader.ReadBytes(bytesLength);
            value = binaryReader.Encoding.GetString(bytes, 0, bytes.Length);
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out byte[] value)
        {
            var bytesLength = binaryReader.ReadUInt16();
            value = binaryReader.ReadBytes(bytesLength);
        }

        public static void ReadValue<T>(this EndianBinaryReader binaryReader, out T value) where T : new()
        {
            value = default;
            value = new T();
            if (value is not IDeserialize<T> deserialize)
            {
                throw new InvalidOperationException($\"error type: {typeof(T).FullName}\");
            }

            deserialize.Deserialize(binaryReader);
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out List<string> outList, BasicTypeEnum basicTypeEnum)
        {
            outList = new List<string>();
            var length = binaryReader.ReadUInt16();
            if (length <= 0)
            {
                return;
            }

            outList = new List<string>(length);
            for (var idx = 0; idx < length; idx++)
            {
                binaryReader.ReadValue(out string item);
                outList.Add(item);
            }
        }

        public static void ReadValue(this EndianBinaryReader binaryReader, out List<byte[]> outList, BasicTypeEnum basicTypeEnum)
        {
            outList = new List<byte[]>();
            var length = binaryReader.ReadUInt16();
            if (length <= 0)
            {
                return;
            }

            outList = new List<byte[]>(length);
            for (var idx = 0; idx < length; idx++)
            {
                // bytes carries a 32-bit length prefix; Binary keeps the original 16-bit read
                if (basicTypeEnum == BasicTypeEnum.Bytes)
                {
                    outList.Add(binaryReader.ReadBytes());
                    continue;
                }
                binaryReader.ReadValue(out byte[] item);
                outList.Add(item);
            }
        }

        public static void ReadValue<T>(this EndianBinaryReader binaryReader, out List<T> outList, BasicTypeEnum basicTypeEnum) where T : new()
        {
            outList = new List<T>();
            IList list = outList;

            var length = binaryReader.ReadUInt16();
            if (length <= 0)
            {
                return;
            }

            for (var idx = 0; idx < length; idx++)
            {
                switch (basicTypeEnum)
                {
                    case BasicTypeEnum.Boolean:
                        list ??= new List<bool>(length);
                        var boolValue = binaryReader.ReadBoolean();
                        list.Add(boolValue);
                        break;
                    case BasicTypeEnum.Int8:
                        list ??= new List<sbyte>(length);
                        var sbyteValue = binaryReader.ReadSByte();
                        list.Add(sbyteValue);
                        break;
                    case BasicTypeEnum.UInt8:
                        list ??= new List<byte>(length);
                        var byteValue = binaryReader.ReadByte();
                        list.Add(byteValue);
                        break;
                    case BasicTypeEnum.UInt16:
                        list ??= new List<ushort>(length);
                        var ushortValue = binaryReader.ReadUInt16();
                        list.Add(ushortValue);
                        break;
                    case BasicTypeEnum.Int16:
                        list ??= new List<short>(length);
                        var shortValue = binaryReader.ReadInt16();
                        list.Add(shortValue);
                        break;
                    case BasicTypeEnum.Int32:
                        list ??= new List<int>(length);
                        var intValue = binaryReader.ReadInt32();
                        list.Add(intValue);
                        break;
                    case BasicTypeEnum.UInt32:
                        list ??= new List<uint>(length);
                        var uintValue = binaryReader.ReadUInt32();
                        list.Add(uintValue);
                        break;
                    case BasicTypeEnum.Int64:
                        list ??= new List<long>(length);
                        var longValue = binaryReader.ReadInt64();
                        list.Add(longValue);
                        break;
                    case BasicTypeEnum.UInt64:
                        list ??= new List<ulong>(length);
                        var ulongValue = binaryReader.ReadUInt64();
                        list.Add(ulongValue);
                        break;
                    case BasicTypeEnum.Float:
                        list ??= new List<float>(length);
                        var singleValue = binaryReader.ReadSingle();
                        list.Add(singleValue);
                        break;
                    case BasicTypeEnum.Double:
                        list ??= new List<double>(length);
                        var doubleValue = binaryReader.ReadDouble();
                        list.Add(doubleValue);
                        break;
                    case BasicTypeEnum.String:
                        list ??= new List<string>(length);
                        var stringValue = binaryReader.ReadString();
                        list.Add(stringValue);
                        break;
                    case BasicTypeEnum.Binary:
                        list ??= new List<byte[]>(length);
                        var binLen = binaryReader.ReadUInt16();
                        list.Add(binaryReader.ReadBytes(binLen));
                        break;
                    case BasicTypeEnum.Custom:
                        list ??= new List<T>(length);
                        if (new T() is IDeserialize<T> item)
                            {
                                item.Deserialize(binaryReader);
                                list.Add(item);
                            }
                        break;
                    default:
                        throw new InvalidOperationException();
                }
            }

            outList = list as List<T>;
        }
    }">>.

protoEnd() ->
   <<"}">>.

spellClassHead(MsgName, MsgId) ->
   <<"\tpublic class ", MsgName/binary, " : ProtocolCore.ISerialize, ProtocolCore.IDeserialize<", MsgName/binary, ">\n\t{\n\t\tpublic const int ProtoId = ", (integer_to_binary(MsgId))/binary, ";\n">>.

%% 成员声明：字段行尾带 mpdf 里的注释，注释列按本类最长行对齐
spellClassMember(FieldList, FieldCmts) ->
   Lines = [gCsField:builtMemberStr(OneTypeName) || OneTypeName <- FieldList],
   gComment:trail(Lines, FieldList, FieldCmts, <<"//">>).

spellCalssDSTem() ->
   <<"\n\t\tpublic byte[] Serialize()\n\t\t{\n\t\t\tusing var memoryStream = new MemoryStream();
\t\t\tusing var binaryWriter = new EndianBinaryWriter(EndianBitConverter.Big, memoryStream);
\t\t\tSerialize(binaryWriter);
\t\t\treturn memoryStream.ToArray();
\t\t}

\t\tpublic void Deserialize(byte[] data)
\t\t{
\t\t\tusing var memoryStream = new MemoryStream(data);
\t\t\tusing var binaryReader = new EndianBinaryReader(EndianBitConverter.Big, memoryStream);
\t\t\tDeserialize(binaryReader);
\t\t}\n">>.

spellCalssSerialize(FieldList) ->
   FunHead = <<"\t\tpublic void Serialize(EndianBinaryWriter binaryWriter)\n\t\t{\n">>,
   FunBody = <<<<(gCsField:builtEncodeStr(OneTypeName))/binary>> || OneTypeName <- FieldList>>,
   <<FunHead/binary, FunBody/binary, "\t\t}\n">>.

spellCalssDeserialize(FieldList) ->
   FunHead = <<"\t\tpublic void Deserialize(EndianBinaryReader binaryReader)\n\t\t{\n">>,
   FunBody = <<<<(gCsField:builtDecodeStr(OneTypeName))/binary>> || OneTypeName <- FieldList>>,
   <<FunHead/binary, FunBody/binary, "\t\t}\n">>.

spellClassEnd() ->
   <<"\t}\n">>.

%% 一个消息类（从 ProtocolCore 之后单独成文件用，同样 4 空格缩进）
spellMsgClass({MsgName, MsgId, FieldList, MsgComment, FieldCmts}) ->
   Doc = gComment:csDoc(MsgComment),
   H = spellClassHead(MsgName, MsgId),
   M = iolist_to_binary(spellClassMember(FieldList, FieldCmts)),
   DS = spellCalssDSTem(),
   S = spellCalssSerialize(FieldList),
   D = spellCalssDeserialize(FieldList),
   E = spellClassEnd(),
   <<Doc/binary, H/binary, M/binary, DS/binary, S/binary, D/binary, E/binary>>.

%% 模块文件自己的文件头：usings + namespace 开头（ProtocolCore 只在入口里有一份）
csModulePreamble() ->
<<(genProto:buildStamp(<<"//">>))/binary, "#pragma warning disable CS8981 // mpdf message names are lowercase by convention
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
">>.

%% 每个 mpdf 模块一个 .cs：pb<模块>.cs，同 namespace，外部 using GenProto 不变
writeCsModule(CSDir, Section, MsgList) ->
   Classes = <<<<(spellMsgClass(Msg))/binary>> || Msg <- MsgList>>,
   Bin = <<(csModulePreamble())/binary, Classes/binary, "}\n">>,
   do_write_cs(CSDir, genProto:pbModName(Section), Bin).

genCs(SortedSProtoList, _SortedErrList, CSDir, _) ->
   %% 按 mpdf 模块拆文件；入口只留 ProtocolCore（工具/接口/枚举），改一条协议只动一个文件
   Groups = genProto:groupBySection(SortedSProtoList),
   SecFiles = [writeCsModule(CSDir, Section, MsgList) || {Section, MsgList} <- Groups],

   %% todo error code

   OutputCsStr = <<(protoHeader())/binary, (protoEnd())/binary>>,
   CSFilename = do_write_cs(CSDir, <<"protoMsg">>, OutputCsStr),

   io:format("protoConvert cs dir : ~s ~n", [CSDir]),
   io:format("protoConvert to cs file ~s (entry) succ.~n", [CSFilename]),
   [io:format("protoConvert to cs file ~s succ.~n", [F]) || F <- SecFiles],
   ok.

do_write_cs(OutDir, NameBin, BinStr) ->
   Filename = filename:join(OutDir, unicode:characters_to_list(<<NameBin/binary, ".cs">>)),
   case genProto:writeOut(Filename, BinStr) of
      ok ->
         ok;
      _Ret ->
         io:format("write to cs file error:~p ~n", [_Ret])
   end,
   Filename.

