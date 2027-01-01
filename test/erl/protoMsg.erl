%% genProto 自动生成, 请勿手动修改 | 内容指纹 e8dc0da2
-module(protoMsg).

-include("protoMsg.hrl").

-define(min8, -128).
-define(max8, 127).
-define(min16, -32768).
-define(max16, 32767).
-define(min32, -2147483648).
-define(max32, 2147483647).
-define(min64, -9223372036854775808).
-define(max64, 9223372036854775807).

-define(minF32, 1.175494351E-38).
-define(maxF32, 3.402823466E+38).
-define(minF64, 2.2250738585072014E-308).
-define(maxF64, 1.7976931348623158E+308).

-define(int8(V), <<V:8>>).
-define(uint8(V), <<V:8>>).
-define(int16(V), <<V:16/big>>).
-define(uint16(V), <<V:16/big>>).
-define(int32(V), <<V:32/big>>).
-define(uint32(V), <<V:32/big>>).
-define(int64(V), <<V:64/big>>).
-define(uint64(V), <<V:64/big>>).
-define(integer(V), (integer(V))).
-define(number(V), (number(V))).
-define(string(V), (string(V))).
-define(binary(V), (binary(V))).
-define(bytes(V), (bytes(V))).
-define(float(V), <<V:32/big-float>>).
-define(double(V), <<V:64/big-float>>).
-define(bool(V), (case V of true -> <<1:8>>; _ -> <<0:8>> end)).
-define(record(V), (case V of undefined -> [<<0:8>>]; V -> [<<1:8>>, subEncode(V)] end)).
-define(list_bool(List), [<<(listLen(List)):16/big>>, [?bool(V) || V <- List]]).
-define(list_int8(List), [<<(listLen(List)):16/big>>, [?int8(V) || V <- List]]).
-define(list_uint8(List), [<<(listLen(List)):16/big>>, [?uint8(V) || V <- List]]).
-define(list_int16(List), [<<(listLen(List)):16/big>>, [?int16(V) || V <- List]]).
-define(list_uint16(List), [<<(listLen(List)):16/big>>, [?uint16(V) || V <- List]]).
-define(list_int32(List), [<<(listLen(List)):16/big>>, [?int32(V) || V <- List]]).
-define(list_uint32(List), [<<(listLen(List)):16/big>>, [?uint32(V) || V <- List]]).
-define(list_int64(List), [<<(listLen(List)):16/big>>, [?int64(V) || V <- List]]).
-define(list_uint64(List), [<<(listLen(List)):16/big>>, [?uint64(V) || V <- List]]).
-define(list_float(List), [<<(listLen(List)):16/big>>, [?float(V) || V <- List]]).
-define(list_double(List), [<<(listLen(List)):16/big>>, [?double(V) || V <- List]]).
-define(list_integer(List), [<<(listLen(List)):16/big>>, [integer(V) || V <- List]]).
-define(list_number(List), [<<(listLen(List)):16/big>>, [number(V) || V <- List]]).
-define(list_string(List), [<<(listLen(List)):16/big>>, [string(V) || V <- List]]).
-define(list_binary(List), [<<(listLen(List)):16/big>>, [binary(V) || V <- List]]).
-define(list_bytes(List), [<<(listLen(List)):16/big>>, [bytes(V) || V <- List]]).
-define(list_record(List), [<<(listLen(List)):16/big>>, [subEncode(V) || V <- List]]).

-define(BinaryShareSize, 65).
-define(BinaryCopyRatio, 1.2).


-compile([nowarn_unused_vars, nowarn_unused_function]).

-export([encodeIol/1, encodeBin/1,  encodeIol/2, subEncode/1, subEncode/2, decode/1,  decodeBin/2, decodeRec/2, getMsgName/1]).

listLen(List) ->
   Len = length(List),
   case Len > 65535 of
      true ->
         throw({list_too_long, Len, List});
      _ ->
         Len
   end.

integer(V) when is_integer(V) ->
   if
      V >= ?min8 andalso V =< ?max8 ->
         <<8:8, <<V:8>>/binary>>;
      V >= ?min16 andalso V =< ?max16 ->
         <<16:8, <<V:16/big>>/binary>>;
      V >= ?min32 andalso V =< ?max32 ->
         <<32:8, <<V:32/big>>/binary>>;
      V >= ?min64 andalso V =< ?max64 ->
         <<64:8, <<V:64/big>>/binary>>;
      true ->
         throw({exceeded_the_integer, V})
   end;
integer(V) ->
   throw({not_an_integer, V}).

number(V) ->
   if
      erlang:is_integer(V) ->
         if
            V >= ?min8 andalso V =< ?max8 ->
               <<8:8, <<V:8>>/binary>>;
            V >= ?min16 andalso V =< ?max16 ->
               <<16:8, <<V:16/big>>/binary>>;
            V >= ?min32 andalso V =< ?max32 ->
               <<32:8, <<V:32/big>>/binary>>;
            V >= ?min64 andalso V =< ?max64 ->
               <<64:8, <<V:64/big>>/binary>>;
            true ->
               throw({exceeded_the_integer, V})
         end;
      erlang:is_float(V) ->
         %% write tag 33 only when the value survives a float32 round-trip;
         %% a plain range check would truncate 0.1 and diverge from TS/C#/Lua
         %% try/catch instead of the deprecated catch expression:
         %% out-of-float32-range values raise badarg, fall back to double (tag 65)
         try <<V:32/big-float>> of
            <<Back:32/big-float>> when Back =:= V ->
               <<33:8, <<V:32/big-float>>/binary>>;
            _ ->
               <<65:8, <<V:64/big-float>>/binary>>
         catch
            error:badarg ->
               <<65:8, <<V:64/big-float>>/binary>>
         end;
      true ->
         throw({is_not_number, V})
   end.

string(Str) when is_binary(Str) ->
   StrLen = byte_size(Str),
   case StrLen > 65535 of
      true ->
         throw({string_too_long, StrLen, Str});
      _ ->
         [<<StrLen:16/big>>, Str]
   end;
string(Str) ->
   case unicode:characters_to_binary(Str, utf8) of
      {error, Encoded, _Rest} ->
         throw({invalid_utf8_string, Str, Encoded});
      {incomplete, Encoded, _Rest} ->
         throw({incomplete_utf8_string, Str, Encoded});
      Str2 ->
         StrLen = byte_size(Str2),
         case StrLen > 65535 of
            true ->
               throw({string_too_long, StrLen, Str});
            _ ->
               [<<StrLen:16/big>>, Str2]
         end
   end.

binary(Bin) when is_binary(Bin) ->
   BinLen = byte_size(Bin),
   case BinLen > 65535 of
      true ->
         throw({binary_too_long, BinLen});
      _ ->
         [<<BinLen:16/big>>, Bin]
   end;
binary(Bin) when is_list(Bin) ->
   binary(erlang:iolist_to_binary(Bin));
binary(Bin) ->
   throw({not_a_binary, Bin}).

%% raw blob with a 32-bit length prefix: no UTF-8 check, limit 2^32-1.
%% Only the length width differs from binary/1 (16 -> 32).
bytes(Bin) when is_binary(Bin) ->
   BinLen = byte_size(Bin),
   case BinLen > 4294967295 of
      true ->
         throw({bytes_too_long, BinLen});
      _ ->
         [<<BinLen:32/big>>, Bin]
   end;
bytes(Bin) when is_list(Bin) ->
   bytes(erlang:iolist_to_binary(Bin));
bytes(Bin) ->
   throw({not_a_binary, Bin}).

deIntegerList(0, MsgBin, RetList) ->
   {lists:reverse(RetList), MsgBin};
deIntegerList(N, MsgBin, RetList) ->
   <<IntBits:8, Int:IntBits/big-signed, LeftBin/binary>> = MsgBin,
   deIntegerList(N - 1, LeftBin, [Int | RetList]).

deNumberList(0, MsgBin, RetList) ->
   {lists:reverse(RetList), MsgBin};
deNumberList(N, MsgBin, RetList) ->
   <<NumBits:8, NumBin/binary>> = MsgBin,
   case NumBits of
      33 ->
         <<Float:32/big-float, LeftBin/binary>> = NumBin,
         deNumberList(N - 1, LeftBin, [Float | RetList]);
      65 ->
         <<Float:64/big-float, LeftBin/binary>> = NumBin,
         deNumberList(N - 1, LeftBin, [Float | RetList]);
      _ ->
         <<Int:NumBits/big-signed, LeftBin/binary>> = NumBin,
         deNumberList(N - 1, LeftBin, [Int | RetList])
   end.

deStringList(0, MsgBin, _RefSize, RetList) ->
   {lists:reverse(RetList), MsgBin};
deStringList(N, MsgBin, RefSize, RetList) ->
   <<Len:16/big, StrBin:Len/binary-unit:8, LeftBin/binary>> = MsgBin,
   case Len < ?BinaryShareSize of
      true ->
         deStringList(N - 1, LeftBin, RefSize, [StrBin | RetList]);
      _ ->
         case RefSize / Len > ?BinaryCopyRatio of
            true ->
               StrBinCopy = binary:copy(StrBin),
               deStringList(N - 1, LeftBin, RefSize, [StrBinCopy | RetList]);
            _ ->
               deStringList(N - 1, LeftBin, RefSize, [StrBin | RetList])
         end
   end.

%% list[bytes]: same as deStringList/4 but each element has a 32-bit length prefix.
deBytesList(0, MsgBin, _RefSize, RetList) ->
   {lists:reverse(RetList), MsgBin};
deBytesList(N, MsgBin, RefSize, RetList) ->
   <<Len:32/big, StrBin:Len/binary-unit:8, LeftBin/binary>> = MsgBin,
   case Len < ?BinaryShareSize of
      true ->
         deBytesList(N - 1, LeftBin, RefSize, [StrBin | RetList]);
      _ ->
         case RefSize / Len > ?BinaryCopyRatio of
            true ->
               StrBinCopy = binary:copy(StrBin),
               deBytesList(N - 1, LeftBin, RefSize, [StrBinCopy | RetList]);
            _ ->
               deBytesList(N - 1, LeftBin, RefSize, [StrBin | RetList])
         end
   end.

deRecordList(0, _MsgId, MsgBin, RetList) ->
   {lists:reverse(RetList), MsgBin};
deRecordList(N, MsgId, MsgBin, RetList) ->
   {Tuple, LeftBin} = decodeRec(MsgId, MsgBin),
   deRecordList(N - 1, MsgId, LeftBin, [Tuple | RetList]).
decode(Bin) ->
   <<MsgId:16/big, MsgBin/binary>> = Bin,
   decodeBin(MsgId, MsgBin).

encodeIol(RecMsg) ->
   encodeIol(erlang:element(1, RecMsg), RecMsg).

encodeBin(RecMsg) ->
   erlang:iolist_to_binary(encodeIol(RecMsg)).

subEncode(RecMsg) ->
   subEncode(erlang:element(1, RecMsg), RecMsg).

encodeIol(test, M) -> pbTest:encodeIol(test, M);
encodeIol(phoneNumber, M) -> pbTest:encodeIol(phoneNumber, M);
encodeIol(person, M) -> pbTest:encodeIol(person, M);
encodeIol(addressBook, M) -> pbTest:encodeIol(addressBook, M);
encodeIol(union, M) -> pbTest:encodeIol(union, M);
encodeIol(tbool, M) -> pbTest:encodeIol(tbool, M);
encodeIol(tint8, M) -> pbTest:encodeIol(tint8, M);
encodeIol(tuint8, M) -> pbTest:encodeIol(tuint8, M);
encodeIol(tint16, M) -> pbTest:encodeIol(tint16, M);
encodeIol(tuint16, M) -> pbTest:encodeIol(tuint16, M);
encodeIol(tint32, M) -> pbTest:encodeIol(tint32, M);
encodeIol(tuint32, M) -> pbTest:encodeIol(tuint32, M);
encodeIol(tint64, M) -> pbTest:encodeIol(tint64, M);
encodeIol(tuint64, M) -> pbTest:encodeIol(tuint64, M);
encodeIol(tinteger, M) -> pbTest:encodeIol(tinteger, M);
encodeIol(tnumber, M) -> pbTest:encodeIol(tnumber, M);
encodeIol(tfloat, M) -> pbTest:encodeIol(tfloat, M);
encodeIol(tdouble, M) -> pbTest:encodeIol(tdouble, M);
encodeIol(tstring, M) -> pbTest:encodeIol(tstring, M);
encodeIol(tlistbool, M) -> pbTest:encodeIol(tlistbool, M);
encodeIol(tlistint8, M) -> pbTest:encodeIol(tlistint8, M);
encodeIol(tlistuint8, M) -> pbTest:encodeIol(tlistuint8, M);
encodeIol(tlistint16, M) -> pbTest:encodeIol(tlistint16, M);
encodeIol(tlistuint16, M) -> pbTest:encodeIol(tlistuint16, M);
encodeIol(tlistint32, M) -> pbTest:encodeIol(tlistint32, M);
encodeIol(tlistuint32, M) -> pbTest:encodeIol(tlistuint32, M);
encodeIol(tlistint64, M) -> pbTest:encodeIol(tlistint64, M);
encodeIol(tlistuint64, M) -> pbTest:encodeIol(tlistuint64, M);
encodeIol(tlistinteger, M) -> pbTest:encodeIol(tlistinteger, M);
encodeIol(tlistnumber, M) -> pbTest:encodeIol(tlistnumber, M);
encodeIol(tlistfloat, M) -> pbTest:encodeIol(tlistfloat, M);
encodeIol(tlistdouble, M) -> pbTest:encodeIol(tlistdouble, M);
encodeIol(tliststring, M) -> pbTest:encodeIol(tliststring, M);
encodeIol(tlistunion, M) -> pbTest:encodeIol(tlistunion, M);
encodeIol(allType, M) -> pbTest:encodeIol(allType, M);
encodeIol(testnull, M) -> pbTest:encodeIol(testnull, M);
encodeIol(tbinary, M) -> pbTest:encodeIol(tbinary, M);
encodeIol(tmap, M) -> pbTest:encodeIol(tmap, M);
encodeIol(toneof, M) -> pbTest:encodeIol(toneof, M);
encodeIol(person1, M) -> pbError:encodeIol(person1, M);
encodeIol(comboLeaf, M) -> pbCombo:encodeIol(comboLeaf, M);
encodeIol(comboNode, M) -> pbCombo:encodeIol(comboNode, M);
encodeIol(comboWrap, M) -> pbCombo:encodeIol(comboWrap, M);
encodeIol(tMapMatrix, M) -> pbCombo:encodeIol(tMapMatrix, M);
encodeIol(tListMatrix, M) -> pbCombo:encodeIol(tListMatrix, M);
encodeIol(tOneofMatrix, M) -> pbCombo:encodeIol(tOneofMatrix, M);
encodeIol(tNestDeep, M) -> pbCombo:encodeIol(tNestDeep, M);
encodeIol(tInterleave, M) -> pbCombo:encodeIol(tInterleave, M);
encodeIol(tMultiOneof, M) -> pbCombo:encodeIol(tMultiOneof, M);
encodeIol(tEmptyEdge, M) -> pbCombo:encodeIol(tEmptyEdge, M);
encodeIol(tScalarRun, M) -> pbCombo:encodeIol(tScalarRun, M);
encodeIol(tRepeatAll, M) -> pbCombo:encodeIol(tRepeatAll, M);
encodeIol(benchLeaf, M) -> pbBench:encodeIol(benchLeaf, M);
encodeIol(tBenchScalar, M) -> pbBench:encodeIol(tBenchScalar, M);
encodeIol(tBenchList, M) -> pbBench:encodeIol(tBenchList, M);
encodeIol(tBenchMap, M) -> pbBench:encodeIol(tBenchMap, M);
encodeIol(tBenchOneof, M) -> pbBench:encodeIol(tBenchOneof, M);
encodeIol(tBenchNested, M) -> pbBench:encodeIol(tBenchNested, M);
encodeIol(tBenchHeavy, M) -> pbBench:encodeIol(tBenchHeavy, M);
encodeIol(tbytes, M) -> pbTest:encodeIol(tbytes, M);
encodeIol(tbytesmap, M) -> pbTest:encodeIol(tbytesmap, M);
encodeIol(_, _) ->
	[].

subEncode(test, {_, V1}) ->
	[?string(V1)];
subEncode(phoneNumber, {_, V1, V2}) ->
	[?record(V1), ?int32(V2)];
subEncode(person, {_, V1, V2, V3, V4}) ->
	[?string(V1), ?int32(V2), ?string(V3), ?list_record(V4)];
subEncode(union, {_, V1, V2}) ->
	[?string(V1), ?int32(V2)];
subEncode(comboLeaf, {_, V1, V2}) ->
	[?int32(V1), ?string(V2)];
subEncode(comboNode, {_, V1, V2, V3}) ->
	[?record(V1), ?list_record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), ?int32(MV3)] || MK3 := MV3 <- V3]] end)];
subEncode(comboWrap, {_, V1, V2, V3}) ->
	[?string(V1), ?record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?int32(MK3), ?string(MV3)] || MK3 := MV3 <- V3]] end)];
subEncode(benchLeaf, {_, V1, V2, V3}) ->
	[?int32(V1), ?string(V2), ?binary(V3)];
subEncode(_, _) ->
	[].

decodeBin(1, M) -> pbTest:decodeBin(1, M);
decodeBin(2, M) -> pbTest:decodeBin(2, M);
decodeBin(3, M) -> pbTest:decodeBin(3, M);
decodeBin(4, M) -> pbTest:decodeBin(4, M);
decodeBin(5, M) -> pbTest:decodeBin(5, M);
decodeBin(6, M) -> pbTest:decodeBin(6, M);
decodeBin(7, M) -> pbTest:decodeBin(7, M);
decodeBin(8, M) -> pbTest:decodeBin(8, M);
decodeBin(9, M) -> pbTest:decodeBin(9, M);
decodeBin(10, M) -> pbTest:decodeBin(10, M);
decodeBin(11, M) -> pbTest:decodeBin(11, M);
decodeBin(12, M) -> pbTest:decodeBin(12, M);
decodeBin(13, M) -> pbTest:decodeBin(13, M);
decodeBin(14, M) -> pbTest:decodeBin(14, M);
decodeBin(15, M) -> pbTest:decodeBin(15, M);
decodeBin(16, M) -> pbTest:decodeBin(16, M);
decodeBin(17, M) -> pbTest:decodeBin(17, M);
decodeBin(18, M) -> pbTest:decodeBin(18, M);
decodeBin(19, M) -> pbTest:decodeBin(19, M);
decodeBin(20, M) -> pbTest:decodeBin(20, M);
decodeBin(21, M) -> pbTest:decodeBin(21, M);
decodeBin(22, M) -> pbTest:decodeBin(22, M);
decodeBin(23, M) -> pbTest:decodeBin(23, M);
decodeBin(24, M) -> pbTest:decodeBin(24, M);
decodeBin(25, M) -> pbTest:decodeBin(25, M);
decodeBin(26, M) -> pbTest:decodeBin(26, M);
decodeBin(27, M) -> pbTest:decodeBin(27, M);
decodeBin(28, M) -> pbTest:decodeBin(28, M);
decodeBin(29, M) -> pbTest:decodeBin(29, M);
decodeBin(30, M) -> pbTest:decodeBin(30, M);
decodeBin(31, M) -> pbTest:decodeBin(31, M);
decodeBin(32, M) -> pbTest:decodeBin(32, M);
decodeBin(33, M) -> pbTest:decodeBin(33, M);
decodeBin(34, M) -> pbTest:decodeBin(34, M);
decodeBin(35, M) -> pbTest:decodeBin(35, M);
decodeBin(36, M) -> pbTest:decodeBin(36, M);
decodeBin(37, M) -> pbTest:decodeBin(37, M);
decodeBin(38, M) -> pbTest:decodeBin(38, M);
decodeBin(39, M) -> pbTest:decodeBin(39, M);
decodeBin(40, M) -> pbError:decodeBin(40, M);
decodeBin(41, M) -> pbCombo:decodeBin(41, M);
decodeBin(42, M) -> pbCombo:decodeBin(42, M);
decodeBin(43, M) -> pbCombo:decodeBin(43, M);
decodeBin(44, M) -> pbCombo:decodeBin(44, M);
decodeBin(45, M) -> pbCombo:decodeBin(45, M);
decodeBin(46, M) -> pbCombo:decodeBin(46, M);
decodeBin(47, M) -> pbCombo:decodeBin(47, M);
decodeBin(48, M) -> pbCombo:decodeBin(48, M);
decodeBin(49, M) -> pbCombo:decodeBin(49, M);
decodeBin(50, M) -> pbCombo:decodeBin(50, M);
decodeBin(51, M) -> pbCombo:decodeBin(51, M);
decodeBin(52, M) -> pbCombo:decodeBin(52, M);
decodeBin(53, M) -> pbBench:decodeBin(53, M);
decodeBin(54, M) -> pbBench:decodeBin(54, M);
decodeBin(55, M) -> pbBench:decodeBin(55, M);
decodeBin(56, M) -> pbBench:decodeBin(56, M);
decodeBin(57, M) -> pbBench:decodeBin(57, M);
decodeBin(58, M) -> pbBench:decodeBin(58, M);
decodeBin(59, M) -> pbBench:decodeBin(59, M);
decodeBin(60, M) -> pbTest:decodeBin(60, M);
decodeBin(61, M) -> pbTest:decodeBin(61, M);
decodeBin(_, _) ->
	{undefinedHer, {}}.

decodeRec(1, LeftBin0) ->
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV1:Len1/binary, LeftBin1/binary>> = LeftBin0,
	case Len1 < ?BinaryShareSize of
		true ->
			V1 = TemStrV1;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V1 = binary:copy(TemStrV1);
				_ ->
					V1 = TemStrV1
			end
	end,
	MsgRec = {test, V1},
	{MsgRec, LeftBin1};
decodeRec(2, LeftBin0) ->
	<<IsUndef1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	case IsUndef1 of
		0 ->
			V1 = undefined,
			LeftBin2 = LeftBin1 ;
		_ ->
			{V1, LeftBin2} = decodeRec(1, LeftBin1)
	end,
	<<V2:32/big-signed, LeftBin3/binary>> = LeftBin2,
	MsgRec = {phoneNumber, V1, V2},
	{MsgRec, LeftBin3};
decodeRec(3, LeftBin0) ->
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV1:Len1/binary, LeftBin1/binary>> = LeftBin0,
	case Len1 < ?BinaryShareSize of
		true ->
			V1 = TemStrV1;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V1 = binary:copy(TemStrV1);
				_ ->
					V1 = TemStrV1
			end
	end,
	<<V2:32/big-signed, LeftBin2/binary>> = LeftBin1,
	<<Len2:16/big-unsigned, TemStrV3:Len2/binary, LeftBin3/binary>> = LeftBin2,
	case Len2 < ?BinaryShareSize of
		true ->
			V3 = TemStrV3;
		_ ->
			case RefSize / Len2 > ?BinaryCopyRatio of
				true ->
					V3 = binary:copy(TemStrV3);
				_ ->
					V3 = TemStrV3
			end
	end,
	<<Len3:16/big-unsigned, LeftBin4/binary>> = LeftBin3,
	{V4, LeftBin5} = deRecordList(Len3, 2, LeftBin4, []),
	MsgRec = {person, V1, V2, V3, V4},
	{MsgRec, LeftBin5};
decodeRec(5, LeftBin0) ->
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV1:Len1/binary, LeftBin1/binary>> = LeftBin0,
	case Len1 < ?BinaryShareSize of
		true ->
			V1 = TemStrV1;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V1 = binary:copy(TemStrV1);
				_ ->
					V1 = TemStrV1
			end
	end,
	<<V2:32/big-signed, LeftBin2/binary>> = LeftBin1,
	MsgRec = {union, V1, V2},
	{MsgRec, LeftBin2};
decodeRec(41, LeftBin0) ->
	<<V1:32/big-signed, LeftBin1/binary>> = LeftBin0,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV2:Len1/binary, LeftBin2/binary>> = LeftBin1,
	case Len1 < ?BinaryShareSize of
		true ->
			V2 = TemStrV2;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V2 = binary:copy(TemStrV2);
				_ ->
					V2 = TemStrV2
			end
	end,
	MsgRec = {comboLeaf, V1, V2},
	{MsgRec, LeftBin2};
decodeRec(42, LeftBin0) ->
	<<IsUndef1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	case IsUndef1 of
		0 ->
			V1 = undefined,
			LeftBin2 = LeftBin1 ;
		_ ->
			{V1, LeftBin2} = decodeRec(41, LeftBin1)
	end,
	<<Len1:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	{V2, LeftBin4} = deRecordList(Len1, 41, LeftBin3, []),
	<<Len2:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V3, LeftBin6} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len3:16/big-unsigned, MK3:Len3/binary, MapBin1/binary>> = MapBin, <<MV3:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK3, MV3, MapAcc)) end)(Len2, LeftBin5, #{}),
	MsgRec = {comboNode, V1, V2, V3},
	{MsgRec, LeftBin6};
decodeRec(43, LeftBin0) ->
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV1:Len1/binary, LeftBin1/binary>> = LeftBin0,
	case Len1 < ?BinaryShareSize of
		true ->
			V1 = TemStrV1;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V1 = binary:copy(TemStrV1);
				_ ->
					V1 = TemStrV1
			end
	end,
	<<IsUndef1:8/big-unsigned, LeftBin2/binary>> = LeftBin1,
	case IsUndef1 of
		0 ->
			V2 = undefined,
			LeftBin3 = LeftBin2 ;
		_ ->
			{V2, LeftBin3} = decodeRec(42, LeftBin2)
	end,
	<<Len2:16/big-unsigned, LeftBin4/binary>> = LeftBin3,
	{V3, LeftBin5} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK3:32/big-signed, MapBin1/binary>> = MapBin, <<Len3:16/big-unsigned, MV3:Len3/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK3, MV3, MapAcc)) end)(Len2, LeftBin4, #{}),
	MsgRec = {comboWrap, V1, V2, V3},
	{MsgRec, LeftBin5};
decodeRec(53, LeftBin0) ->
	<<V1:32/big-signed, LeftBin1/binary>> = LeftBin0,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV2:Len1/binary, LeftBin2/binary>> = LeftBin1,
	case Len1 < ?BinaryShareSize of
		true ->
			V2 = TemStrV2;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V2 = binary:copy(TemStrV2);
				_ ->
					V2 = TemStrV2
			end
	end,
	<<Len2:16/big-unsigned, TemStrV3:Len2/binary, LeftBin3/binary>> = LeftBin2,
	case Len2 < ?BinaryShareSize of
		true ->
			V3 = TemStrV3;
		_ ->
			case RefSize / Len2 > ?BinaryCopyRatio of
				true ->
					V3 = binary:copy(TemStrV3);
				_ ->
					V3 = TemStrV3
			end
	end,
	MsgRec = {benchLeaf, V1, V2, V3},
	{MsgRec, LeftBin3};
decodeRec(_, _) ->
	{{}, <<>>}.

getMsgName(1)-> test;
getMsgName(2)-> phoneNumber;
getMsgName(3)-> person;
getMsgName(4)-> addressBook;
getMsgName(5)-> union;
getMsgName(6)-> tbool;
getMsgName(7)-> tint8;
getMsgName(8)-> tuint8;
getMsgName(9)-> tint16;
getMsgName(10)-> tuint16;
getMsgName(11)-> tint32;
getMsgName(12)-> tuint32;
getMsgName(13)-> tint64;
getMsgName(14)-> tuint64;
getMsgName(15)-> tinteger;
getMsgName(16)-> tnumber;
getMsgName(17)-> tfloat;
getMsgName(18)-> tdouble;
getMsgName(19)-> tstring;
getMsgName(20)-> tlistbool;
getMsgName(21)-> tlistint8;
getMsgName(22)-> tlistuint8;
getMsgName(23)-> tlistint16;
getMsgName(24)-> tlistuint16;
getMsgName(25)-> tlistint32;
getMsgName(26)-> tlistuint32;
getMsgName(27)-> tlistint64;
getMsgName(28)-> tlistuint64;
getMsgName(29)-> tlistinteger;
getMsgName(30)-> tlistnumber;
getMsgName(31)-> tlistfloat;
getMsgName(32)-> tlistdouble;
getMsgName(33)-> tliststring;
getMsgName(34)-> tlistunion;
getMsgName(35)-> allType;
getMsgName(36)-> testnull;
getMsgName(37)-> tbinary;
getMsgName(38)-> tmap;
getMsgName(39)-> toneof;
getMsgName(40)-> person1;
getMsgName(41)-> comboLeaf;
getMsgName(42)-> comboNode;
getMsgName(43)-> comboWrap;
getMsgName(44)-> tMapMatrix;
getMsgName(45)-> tListMatrix;
getMsgName(46)-> tOneofMatrix;
getMsgName(47)-> tNestDeep;
getMsgName(48)-> tInterleave;
getMsgName(49)-> tMultiOneof;
getMsgName(50)-> tEmptyEdge;
getMsgName(51)-> tScalarRun;
getMsgName(52)-> tRepeatAll;
getMsgName(53)-> benchLeaf;
getMsgName(54)-> tBenchScalar;
getMsgName(55)-> tBenchList;
getMsgName(56)-> tBenchMap;
getMsgName(57)-> tBenchOneof;
getMsgName(58)-> tBenchNested;
getMsgName(59)-> tBenchHeavy;
getMsgName(60)-> tbytes;
getMsgName(61)-> tbytesmap;
getMsgName(_) -> undefined.

