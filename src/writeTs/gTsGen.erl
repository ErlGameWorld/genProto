-module(gTsGen).

-export([
   genTs/4
]).

spellClassHead(MsgName, MsgId) ->
   <<"export class ", MsgName/binary, " {\n",
     "\tpublic static readonly PROTO_ID = ", (integer_to_binary(MsgId))/binary, ";\n",
     "\tpublic msgId: number = ", (integer_to_binary(MsgId))/binary, ";\n">>.

%% 成员声明：字段行尾带 mpdf 里的注释，注释列按本类最长行对齐
spellClassMember(FieldList, FieldCmts) ->
   Lines = [gTsField:builtMemberStr(OneTypeName) || OneTypeName <- FieldList],
   gComment:trail(Lines, FieldList, FieldCmts, <<"//">>).

spellClassSerialize(FieldList) ->
   FunHead = <<"\n\tpublic encode(byteArray: ByteArray): void {\n">>,
   FunBody =
      case FieldList of
         [] ->
            <<"\t\t\tvoid byteArray;\n">>;
         _ ->
            <<<<(gTsField:builtEncodeStr(OneTypeName))/binary>> || OneTypeName <- FieldList>>
      end,
   <<FunHead/binary, FunBody/binary, "\t}\n">>.

spellClassDeserialize(FieldList) ->
   FunHead = <<"\n\tpublic decode(byteArray: ByteArray): void {\n">>,
   FunBody =
      case FieldList of
         [] ->
            <<"\t\t\tvoid byteArray;\n">>;
         _ ->
            <<<<(gTsField:builtDecodeStr(OneTypeName))/binary>> || OneTypeName <- FieldList>>
      end,
   <<FunHead/binary, FunBody/binary, "\t}\n">>.

spellClassEnd() ->
   <<"}\n\n">>.

spellMsgClass({MsgName, MsgId, FieldList, MsgComment, FieldCmts}) ->
   Doc = gComment:tsDoc(MsgComment),
   H = spellClassHead(MsgName, MsgId),
   M = iolist_to_binary(spellClassMember(FieldList, FieldCmts)),
   E = spellClassSerialize(FieldList),
   D = spellClassDeserialize(FieldList),
   End = spellClassEnd(),
   <<Doc/binary, H/binary, M/binary, E/binary, D/binary, End/binary>>.

%% 字段类型里引用到的消息名（list[...] / map<K,V> / oneof 都要钻进去）
fieldRefs({oneof, _Name, Branches}) -> lists:append([typeRefs(T) || {T, _} <- Branches]);
fieldRefs({TypeStr, _Name}) -> typeRefs(TypeStr);
fieldRefs(_) -> [].

typeRefs(<<"list[", Rest/binary>>) ->
   [Inner | _] = binary:split(Rest, <<"]">>),
   typeRefs(Inner);
typeRefs(<<"map<", Rest/binary>>) ->
   case binary:split(Rest, <<",">>) of
      [K, VRaw] ->
         [V | _] = binary:split(VRaw, <<">">>),
         typeRefs(K) ++ typeRefs(V);
      _ ->
         []
   end;
typeRefs(T) ->
   [T].

%% 本消息引用了哪些「别的模块」的消息类 -> 需要 import 才能 new
msgRefs({_Name, _Id, FieldList, _, _}, SecOf) ->
   All = lists:append([fieldRefs(F) || F <- FieldList]),
   lists:usort([{R, maps:get(R, SecOf)} || R <- All, maps:is_key(R, SecOf)]).

%% 每个 mpdf 模块一个 .ts：pb<模块>.ts，导出本模块的消息类 + MESSAGES 注册表
writeTsModule(TsDir, Section, MsgList, SecOf) ->
   Classes = <<<<(spellMsgClass(Msg))/binary>> || Msg <- MsgList>>,
   ModName = genProto:pbModName(Section),
   ExtRefs = lists:usort(lists:append([
      [{R, S} || {R, S} <- msgRefs(Msg, SecOf), S =/= Section] || Msg <- MsgList
   ])),
   RefImports = <<<<"import { ", R/binary, " } from \"./", (genProto:pbModName(S))/binary, ".ts\";\n">> || {R, S} <- ExtRefs>>,
   MsgEntries = <<<<"\t", (integer_to_binary(Id))/binary, ": ", Name/binary, ",\n">> || {Name, Id, _, _, _} <- MsgList>>,
   Bin = unicode:characters_to_binary([
      (genProto:buildStamp(<<"//">>)),
      "// 模块 ", Section, " -> ", ModName, "：本文件由 genProto 按 mpdf 模块拆分生成\n",
      "import type { ByteArray, ProtoMessage } from \"./protoMsg.ts\";\n",
      RefImports,
      "\n",
      Classes,
      "export const MESSAGES: Record<number, new () => ProtoMessage> = {\n",
      MsgEntries,
      "};\n"
   ]),
   do_write_ts(TsDir, ModName, Bin).

genTs(SortedSProtoList, _SortedErrList, TsDir, _) ->
   Groups = genProto:groupBySection(SortedSProtoList),
   SecOf = maps:from_list([{Name, Sec} || {Sec, Msgs} <- Groups, {Name, _, _, _, _} <- Msgs]),
   SecFiles = [writeTsModule(TsDir, Sec, Msgs, SecOf) || {Sec, Msgs} <- Groups],
   Indexed = lists:zip(lists:seq(1, length(Groups)), Groups),

   %% 入口：import 各模块的注册表 -> 合并 -> 再 export * 出去，外部 import 路径不变
   Imports = <<<<"import { MESSAGES as M", (integer_to_binary(I))/binary, " } from \"./", (genProto:pbModName(Sec))/binary, ".ts\";\n">> || {I, {Sec, _}} <- Indexed>>,
   ReExports = <<<<"export * from \"./", (genProto:pbModName(Sec))/binary, ".ts\";\n">> || {_I, {Sec, _}} <- Indexed>>,
   AssignArgs = iolist_to_binary([[", M", integer_to_binary(I)] || {I, _} <- Indexed]),

   %% 生成ByteArray工具类
   ByteArrayCode = spellByteArray(),

   %% 生成消息名称映射
   MsgNameCode = spellMsgNameMap(SortedSProtoList),

   %% 生成消息工厂（构造器表由各模块的 MESSAGES 合并而来）
   MsgFactoryCode = spellMsgFactory(AssignArgs),

   FullCode = unicode:characters_to_binary([
      (genProto:buildStamp(<<"//">>)),
      Imports,
      ReExports,
      "\n",
      ByteArrayCode,
      "\n\n",
      MsgNameCode,
      "\n",
      MsgFactoryCode
   ]),

   TsFilename = do_write_ts(TsDir, <<"protoMsg">>, FullCode),
   io:format("Generate TypeScript entry: ~s ~n", [TsFilename]),
   [io:format("Generate TypeScript module: ~s ~n", [F]) || F <- SecFiles],
   ok.

spellByteArray() ->
<<"const textEncoder = new TextEncoder();
const textDecoder = new TextDecoder();

export class ByteArray {
    private buffer: Uint8Array;
    private view: DataView;
    private position: number = 0;
    private capacity: number;

    constructor(initialCapacity: number = 2048) {
        this.capacity = initialCapacity;
        this.buffer = new Uint8Array(initialCapacity);
        this.view = new DataView(this.buffer.buffer);
    }

    private ensureCapacity(bytes: number): void {
        if (this.position + bytes > this.capacity) {
            // setBytes can set capacity to 0; 0*2 stays 0, so seed growth from 16
            let newCapacity = this.capacity > 0 ? this.capacity * 2 : 16;
            while (this.position + bytes > newCapacity) {
                newCapacity *= 2;
            }
            const newBuffer = new Uint8Array(newCapacity);
            newBuffer.set(this.buffer);
            this.buffer = newBuffer;
            this.view = new DataView(this.buffer.buffer);
            this.capacity = newCapacity;
        }
    }

    private checkAvailable(bytes: number): void {
        if (this.position + bytes > this.buffer.length) {
            throw new Error(`Buffer underflow: need ${bytes} bytes, available ${this.buffer.length - this.position}`);
        }
    }

    public write_bool(value: boolean): void {
        this.ensureCapacity(1);
        this.buffer[this.position++] = value ? 1 : 0;
    }

    public write_int8(value: number): void {
        if (value < -128 || value > 127) {
            throw new Error(`int8 value out of range: ${value}`);
        }
        this.ensureCapacity(1);
        this.view.setInt8(this.position++, value);
    }

    public write_uint8(value: number): void {
        if (value < 0 || value > 255) {
            throw new Error(`uint8 value out of range: ${value}`);
        }
        this.ensureCapacity(1);
        this.buffer[this.position++] = value;
    }

    public write_int16(value: number): void {
        if (value < -32768 || value > 32767) {
            throw new Error(`int16 value out of range: ${value}`);
        }
        this.ensureCapacity(2);
        this.view.setInt16(this.position, value, false); // big endian
        this.position += 2;
    }

    public write_uint16(value: number): void {
        if (value < 0 || value > 65535) {
            throw new Error(`uint16 value out of range: ${value}`);
        }
        this.ensureCapacity(2);
        this.view.setUint16(this.position, value, false);
        this.position += 2;
    }

    public write_int32(value: number): void {
        if (value < -2147483648 || value > 2147483647) {
            throw new Error(`int32 value out of range: ${value}`);
        }
        this.ensureCapacity(4);
        this.view.setInt32(this.position, value, false);
        this.position += 4;
    }

    public write_uint32(value: number): void {
        if (value < 0 || value > 4294967295) {
            throw new Error(`uint32 value out of range: ${value}`);
        }
        this.ensureCapacity(4);
        this.view.setUint32(this.position, value, false);
        this.position += 4;
    }

    public write_int64(value: bigint): void {
        this.ensureCapacity(8);
        this.view.setBigInt64(this.position, value, false);
        this.position += 8;
    }

    public write_uint64(value: bigint): void {
        this.ensureCapacity(8);
        this.view.setBigUint64(this.position, value, false);
        this.position += 8;
    }

    public write_float(value: number): void {
        if (isNaN(value) || !isFinite(value)) {
            throw new Error(`Invalid float value: ${value}`);
        }
        this.ensureCapacity(4);
        this.view.setFloat32(this.position, value, false);
        this.position += 4;
    }

    public write_double(value: number): void {
        if (isNaN(value) || !isFinite(value)) {
            throw new Error(`Invalid double value: ${value}`);
        }
        this.ensureCapacity(8);
        this.view.setFloat64(this.position, value, false);
        this.position += 8;
    }

    public write_string(value: string): void {
        if (!value) value = '';
        
        const maxLength = value.length * 4;
        this.ensureCapacity(maxLength + 2);
        
        const lengthPos = this.position;
        this.position += 2;
        
        const result = textEncoder.encodeInto(value, this.buffer.subarray(this.position));
        const written = result.written || 0;
        
        if (written > 65535) {
            throw new Error(`String too long: ${written} bytes (max: 65535)`);
        }
        
        this.view.setUint16(lengthPos, written, false);
        this.position += written;
    }

    public write_binary(value: Uint8Array | null | undefined): void {
        const bin = value || new Uint8Array();
        if (bin.length > 65535) {
            throw new Error(`Binary too long: ${bin.length} bytes (max: 65535)`);
        }
        this.write_uint16(bin.length);
        this.ensureCapacity(bin.length);
        this.buffer.set(bin, this.position);
        this.position += bin.length;
    }

    // bytes: the same wire layout as binary, only the length prefix is 4 bytes (max 2^32-1)
    public write_bytes(value: Uint8Array | null | undefined): void {
        const bin = value || new Uint8Array();
        this.write_uint32(bin.length);
        this.ensureCapacity(bin.length);
        this.buffer.set(bin, this.position);
        this.position += bin.length;
    }

    public write_integer(value: number): void {
        if (!Number.isInteger(value)) {
            throw new Error(`write_integer: value must be an integer, got ${value}`);
        }
        if (value >= -128 && value <= 127) {
            this.write_uint8(8);
            this.write_int8(value);
        } else if (value >= -32768 && value <= 32767) {
            this.write_uint8(16);
            this.write_int16(value);
        } else if (value >= -2147483648 && value <= 2147483647) {
            this.write_uint8(32);
            this.write_int32(value);
        } else {
            // out-of-int64 values would be silently truncated by setBigInt64, so reject them first
            if (value < -9223372036854775808 || value > 9223372036854775807) {
                throw new Error(`write_integer: value out of int64 range, got ${value}`);
            }
            this.write_uint8(64);
            this.write_int64(BigInt(value));
        }
    }

    public write_number(value: number): void {
        // must also be inside int64: 1.0e300 is an integer too, and BigInt would truncate it to 0
        if (Number.isInteger(value) && value >= -9223372036854775808 && value <= 9223372036854775807) {
            this.write_integer(value);
        } else if (Math.fround(value) === value) {
            this.write_uint8(33);
            this.write_float(value);
        } else {
            this.write_uint8(65);
            this.write_double(value);
        }
    }

    public read_bool(): boolean {
        this.checkAvailable(1);
        return this.buffer[this.position++] !== 0;
    }

    public read_int8(): number {
        this.checkAvailable(1);
        return this.view.getInt8(this.position++);
    }

    public read_uint8(): number {
        this.checkAvailable(1);
        return this.buffer[this.position++];
    }

    public read_int16(): number {
        this.checkAvailable(2);
        const value = this.view.getInt16(this.position, false);
        this.position += 2;
        return value;
    }

    public read_uint16(): number {
        this.checkAvailable(2);
        const value = this.view.getUint16(this.position, false);
        this.position += 2;
        return value;
    }

    public read_int32(): number {
        this.checkAvailable(4);
        const value = this.view.getInt32(this.position, false);
        this.position += 4;
        return value;
    }

    public read_uint32(): number {
        this.checkAvailable(4);
        const value = this.view.getUint32(this.position, false);
        this.position += 4;
        return value;
    }

    public read_int64(): bigint {
        this.checkAvailable(8);
        const value = this.view.getBigInt64(this.position, false);
        this.position += 8;
        return value;
    }

    public read_uint64(): bigint {
        this.checkAvailable(8);
        const value = this.view.getBigUint64(this.position, false);
        this.position += 8;
        return value;
    }

    public read_float(): number {
        this.checkAvailable(4);
        const value = this.view.getFloat32(this.position, false);
        this.position += 4;
        return value;
    }

    public read_double(): number {
        this.checkAvailable(8);
        const value = this.view.getFloat64(this.position, false);
        this.position += 8;
        return value;
    }

    public read_string(): string {
        const length = this.read_uint16();
        this.checkAvailable(length);

        const str = textDecoder.decode(this.buffer.subarray(this.position, this.position + length));
        this.position += length;
        return str;
    }

    public read_binary(): Uint8Array {
        const length = this.read_uint16();
        this.checkAvailable(length);
        const bin = this.buffer.slice(this.position, this.position + length);
        this.position += length;
        return bin;
    }

    public read_bytes(): Uint8Array {
        const length = this.read_uint32();
        this.checkAvailable(length);
        const bin = this.buffer.slice(this.position, this.position + length);
        this.position += length;
        return bin;
    }

    public read_integer(): number {
        const tag = this.read_uint8();
        switch (tag) {
            case 8: return this.read_int8();
            case 16: return this.read_int16();
            case 32: return this.read_int32();
            case 64: return Number(this.read_int64());
            default: throw new Error(`Unknown integer tag: ${tag}`);
        }
    }

    public read_number(): number {
        const tag = this.read_uint8();
        switch (tag) {
            case 8: return this.read_int8();
            case 16: return this.read_int16();
            case 32: return this.read_int32();
            case 64: return Number(this.read_int64());
            case 33: return this.read_float();
            case 65: return this.read_double();
            default: throw new Error(`Invalid number tag: ${tag}`);
        }
    }

    public write_list<T>(list: T[] | null | undefined, writer: (val: T) => void): void {
        if (!list) {
            this.write_uint16(0);
            return;
        }
        const length = list.length;
        if (length > 65535) {
            throw new Error(`List too long: ${length} (max: 65535)`);
        }
        this.write_uint16(length);
        for (let i = 0; i < length; i++) {
            writer(list[i]);
        }
    }

    public read_list<T>(reader: () => T): T[] {
        const length = this.read_uint16();
        const list = new Array<T>(length);
        for (let i = 0; i < length; i++) {
            list[i] = reader();
        }
        return list;
    }

    public write_map<K, V>(map: Map<K, V> | null | undefined, writeKey: (k: K) => void, writeVal: (v: V) => void): void {
        if (!map) {
            this.write_uint16(0);
            return;
        }
        const length = map.size;
        if (length > 65535) {
            throw new Error(`Map too long: ${length} (max: 65535)`);
        }
        this.write_uint16(length);
        for (const [k, v] of map) {
            writeKey(k);
            writeVal(v);
        }
    }

    public read_map<K, V>(readKey: () => K, readVal: () => V): Map<K, V> {
        const length = this.read_uint16();
        const map = new Map<K, V>();
        for (let i = 0; i < length; i++) {
            const k = readKey();
            const v = readVal();
            map.set(k, v);
        }
        return map;
    }

    public getBytes(): Uint8Array {
        return this.buffer.slice(0, this.position);
    }

    public getBytesAsArray(): number[] {
        return Array.from(this.buffer.subarray(0, this.position));
    }

    public setBytes(bytes: Uint8Array | number[], copy: boolean = false): void {
        if (bytes instanceof Uint8Array) {
            if (copy) {
                this.buffer = new Uint8Array(bytes.length);
                this.buffer.set(bytes);
            } else {
                this.buffer = bytes;
            }
            this.capacity = bytes.length;
        } else {
            this.buffer = new Uint8Array(bytes);
            this.capacity = bytes.length;
        }
        this.view = new DataView(this.buffer.buffer, this.buffer.byteOffset, this.buffer.byteLength);
        this.position = 0;
    }
}

export interface ProtoMessage {
    msgId: number;
    encode(byteArray: ByteArray): void;
    decode(byteArray: ByteArray): void;
}">>.

spellMsgNameMap(SortedSProtoList) ->
   FunSpell =
      fun({MsgName, MsgId, _FieldList, _MsgComment, _FieldCmts}, BinAcc) ->
         <<BinAcc/binary, "\t", (integer_to_binary(MsgId))/binary, ": '", MsgName/binary, "',\n">>
      end,
   Body = lists:foldl(FunSpell, <<>>, SortedSProtoList),
   <<"export const ProtoMsgName = {\n", Body/binary, "};\n">>.

spellMsgFactory(AssignArgs) ->
   <<"export class MessageFactory {\n",
     "\tprivate static readonly messageConstructors: Record<number, new () => ProtoMessage> = Object.assign({}",
     AssignArgs/binary,
     ") as Record<number, new () => ProtoMessage>;\n",
     "\n",
     "\tpublic static deserializeFromBytes(data: Uint8Array | number[]): ProtoMessage {\n",
     "\t\tconst byteArray = new ByteArray();\n",
     "\t\tbyteArray.setBytes(data, false);\n",
     "\t\tconst msgId = byteArray.read_uint16();\n",
     "\t\tconst Constructor = MessageFactory.messageConstructors[msgId];\n",
     "\t\tif (!Constructor) {\n",
     "\t\t\tthrow new Error(`Unknown message ID: ${msgId}`);\n",
     "\t\t}\n",
     "\t\tconst instance = new Constructor();\n",
     "\t\tinstance.decode(byteArray);\n",
     "\t\treturn instance;\n",
     "\t}\n",
     "\n",
     "\tpublic static serializeToBytes(message: ProtoMessage): Uint8Array {\n",
     "\t\tconst byteArray = new ByteArray();\n",
     "\t\tbyteArray.write_uint16(message.msgId);\n",
     "\t\tmessage.encode(byteArray);\n",
     "\t\treturn byteArray.getBytes();\n",
     "\t}\n",
     "}\n">>.

do_write_ts(TsDir, NameBin, Content) ->
   FilePath = filename:join(TsDir, unicode:characters_to_list(<<NameBin/binary, ".ts">>)),
   ok = filelib:ensure_dir(FilePath),
   ok = genProto:writeOut(FilePath, Content),
   FilePath.
