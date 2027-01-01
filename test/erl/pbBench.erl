%% genProto 自动生成, 请勿手动修改 | 内容指纹 b6ced1f7
-module(pbBench).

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

-export([encodeIol/2, subEncode/1, subEncode/2, decodeRec/2, decodeBin/2]).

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
encodeIol(benchLeaf, {_, V1, V2, V3}) ->
	[<<53:16/big-unsigned>>, ?int32(V1), ?string(V2), ?binary(V3)];
encodeIol(tBenchScalar, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24}) ->
	[<<54:16/big-unsigned>>, ?int32(V1), ?int32(V2), ?int32(V3), ?int32(V4), ?int32(V5), ?int32(V6), ?int32(V7), ?int32(V8), ?int64(V9), ?int64(V10), ?int64(V11), ?int64(V12), ?string(V13), ?string(V14), ?string(V15), ?string(V16), ?binary(V17), ?binary(V18), ?binary(V19), ?binary(V20), ?bool(V21), ?bool(V22), ?float(V23), ?double(V24)];
encodeIol(tBenchList, {_, V1, V2, V3, V4, V5}) ->
	[<<55:16/big-unsigned>>, ?list_int32(V1), ?list_string(V2), ?list_binary(V3), ?list_record(V4), ?list_record(V5)];
encodeIol(tBenchMap, {_, V1, V2, V3, V4, V5}) ->
	[<<56:16/big-unsigned>>, (case V1 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V1)):16/big>>, [ [?string(MK1), ?int32(MV1)] || MK1 := MV1 <- V1]] end), (case V2 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V2)):16/big>>, [ [?int32(MK2), ?string(MV2)] || MK2 := MV2 <- V2]] end), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), subEncode(MV3)] || MK3 := MV3 <- V3]] end), (case V4 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V4)):16/big>>, [ [?string(MK4), subEncode(MV4)] || MK4 := MV4 <- V4]] end), (case V5 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V5)):16/big>>, [ [?string(MK5), ?string(MV5)] || MK5 := MV5 <- V5]] end)];
encodeIol(tBenchOneof, {_, V1, V2, V3, V4, V5}) ->
	[<<57:16/big-unsigned>>, ?int32(V1), (case V2 of undefined -> <<0:8>>; {gold, OV1} -> [<<1:8>>, ?int32(OV1)]; {coupon, OV2} -> [<<2:8>>, ?string(OV2)]; {leaf, OV3} -> [<<3:8>>, subEncode(OV3)]; {phone, OV4} -> [<<4:8>>, subEncode(OV4)]; _ -> throw({invalid_oneof, V2}) end), (case V3 of undefined -> <<0:8>>; {code, OV1} -> [<<1:8>>, ?int32(OV1)]; {note, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V3}) end), (case V4 of undefined -> <<0:8>>; {raw, OV1} -> [<<1:8>>, ?binary(OV1)]; {text, OV2} -> [<<2:8>>, ?string(OV2)]; {blob, OV3} -> [<<3:8>>, subEncode(OV3)]; _ -> throw({invalid_oneof, V4}) end), ?string(V5)];
encodeIol(tBenchNested, {_, V1, V2, V3, V4, V5}) ->
	[<<58:16/big-unsigned>>, ?record(V1), ?record(V2), ?record(V3), ?list_record(V4), ?list_record(V5)];
encodeIol(tBenchHeavy, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15}) ->
	[<<59:16/big-unsigned>>, ?int32(V1), ?string(V2), ?record(V3), ?list_record(V4), ?list_int32(V5), ?list_string(V6), ?list_binary(V7), (case V8 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V8)):16/big>>, [ [?string(MK8), ?int32(MV8)] || MK8 := MV8 <- V8]] end), (case V9 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V9)):16/big>>, [ [?int32(MK9), ?string(MV9)] || MK9 := MV9 <- V9]] end), (case V10 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V10)):16/big>>, [ [?string(MK10), subEncode(MV10)] || MK10 := MV10 <- V10]] end), (case V11 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V11)):16/big>>, [ [?string(MK11), subEncode(MV11)] || MK11 := MV11 <- V11]] end), (case V12 of undefined -> <<0:8>>; {gold, OV1} -> [<<1:8>>, ?int32(OV1)]; {coupon, OV2} -> [<<2:8>>, ?string(OV2)]; {leaf, OV3} -> [<<3:8>>, subEncode(OV3)]; {phone, OV4} -> [<<4:8>>, subEncode(OV4)]; _ -> throw({invalid_oneof, V12}) end), (case V13 of undefined -> <<0:8>>; {code, OV1} -> [<<1:8>>, ?int32(OV1)]; {note, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V13}) end), ?binary(V14), ?list_record(V15)];
encodeIol(_, _) ->
	[].

subEncode(RecMsg) ->
	subEncode(erlang:element(1, RecMsg), RecMsg).

subEncode(benchLeaf, {_, V1, V2, V3}) ->
	[?int32(V1), ?string(V2), ?binary(V3)];
subEncode(Name, Tuple) ->
	protoMsg:subEncode(Name, Tuple).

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
decodeRec(MsgId, Bin) ->
	protoMsg:decodeRec(MsgId, Bin).

decodeBin(53, LeftBin0) ->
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
	{benchHer, {benchLeaf, V1, V2, V3}};
decodeBin(54, LeftBin0) ->
	<<V1:32/big-signed, V2:32/big-signed, V3:32/big-signed, V4:32/big-signed, V5:32/big-signed, V6:32/big-signed, V7:32/big-signed, V8:32/big-signed, V9:64/big-signed, V10:64/big-signed, V11:64/big-signed, V12:64/big-signed, LeftBin1/binary>> = LeftBin0,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV13:Len1/binary, LeftBin2/binary>> = LeftBin1,
	case Len1 < ?BinaryShareSize of
		true ->
			V13 = TemStrV13;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V13 = binary:copy(TemStrV13);
				_ ->
					V13 = TemStrV13
			end
	end,
	<<Len2:16/big-unsigned, TemStrV14:Len2/binary, LeftBin3/binary>> = LeftBin2,
	case Len2 < ?BinaryShareSize of
		true ->
			V14 = TemStrV14;
		_ ->
			case RefSize / Len2 > ?BinaryCopyRatio of
				true ->
					V14 = binary:copy(TemStrV14);
				_ ->
					V14 = TemStrV14
			end
	end,
	<<Len3:16/big-unsigned, TemStrV15:Len3/binary, LeftBin4/binary>> = LeftBin3,
	case Len3 < ?BinaryShareSize of
		true ->
			V15 = TemStrV15;
		_ ->
			case RefSize / Len3 > ?BinaryCopyRatio of
				true ->
					V15 = binary:copy(TemStrV15);
				_ ->
					V15 = TemStrV15
			end
	end,
	<<Len4:16/big-unsigned, TemStrV16:Len4/binary, LeftBin5/binary>> = LeftBin4,
	case Len4 < ?BinaryShareSize of
		true ->
			V16 = TemStrV16;
		_ ->
			case RefSize / Len4 > ?BinaryCopyRatio of
				true ->
					V16 = binary:copy(TemStrV16);
				_ ->
					V16 = TemStrV16
			end
	end,
	<<Len5:16/big-unsigned, TemStrV17:Len5/binary, LeftBin6/binary>> = LeftBin5,
	case Len5 < ?BinaryShareSize of
		true ->
			V17 = TemStrV17;
		_ ->
			case RefSize / Len5 > ?BinaryCopyRatio of
				true ->
					V17 = binary:copy(TemStrV17);
				_ ->
					V17 = TemStrV17
			end
	end,
	<<Len6:16/big-unsigned, TemStrV18:Len6/binary, LeftBin7/binary>> = LeftBin6,
	case Len6 < ?BinaryShareSize of
		true ->
			V18 = TemStrV18;
		_ ->
			case RefSize / Len6 > ?BinaryCopyRatio of
				true ->
					V18 = binary:copy(TemStrV18);
				_ ->
					V18 = TemStrV18
			end
	end,
	<<Len7:16/big-unsigned, TemStrV19:Len7/binary, LeftBin8/binary>> = LeftBin7,
	case Len7 < ?BinaryShareSize of
		true ->
			V19 = TemStrV19;
		_ ->
			case RefSize / Len7 > ?BinaryCopyRatio of
				true ->
					V19 = binary:copy(TemStrV19);
				_ ->
					V19 = TemStrV19
			end
	end,
	<<Len8:16/big-unsigned, TemStrV20:Len8/binary, LeftBin9/binary>> = LeftBin8,
	case Len8 < ?BinaryShareSize of
		true ->
			V20 = TemStrV20;
		_ ->
			case RefSize / Len8 > ?BinaryCopyRatio of
				true ->
					V20 = binary:copy(TemStrV20);
				_ ->
					V20 = TemStrV20
			end
	end,
	<<Bool1:8/big-unsigned, LeftBin10/binary>> = LeftBin9,
	V21 = Bool1 =:= 1,
	<<Bool2:8/big-unsigned, LeftBin11/binary>> = LeftBin10,
	V22 = Bool2 =:= 1,
	<<V23:32/big-float, V24:64/big-float, LeftBin12/binary>> = LeftBin11,
	{benchHer, {tBenchScalar, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24}};
decodeBin(55, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	<<ListBin1:Len1/big-binary-unit:32, LeftBin2/binary>> = LeftBin1,
	V1 = [TemV || <<TemV:32/big-signed>> <= ListBin1],
	<<Len2:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	RefSize = binary:referenced_byte_size(LeftBin0),
	{V2, LeftBin4} = deStringList(Len2, LeftBin3, RefSize, []),
	<<Len3:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V3, LeftBin6} = deStringList(Len3, LeftBin5, RefSize, []),
	<<Len4:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V4, LeftBin8} = deRecordList(Len4, 53, LeftBin7, []),
	<<Len5:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V5, LeftBin10} = deRecordList(Len5, 41, LeftBin9, []),
	{benchHer, {tBenchList, V1, V2, V3, V4, V5}};
decodeBin(56, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	{V1, LeftBin2} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len2:16/big-unsigned, MK1:Len2/binary, MapBin1/binary>> = MapBin, <<MV1:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK1, MV1, MapAcc)) end)(Len1, LeftBin1, #{}),
	<<Len3:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	{V2, LeftBin4} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK2:32/big-signed, MapBin1/binary>> = MapBin, <<Len4:16/big-unsigned, MV2:Len4/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK2, MV2, MapAcc)) end)(Len3, LeftBin3, #{}),
	<<Len5:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V3, LeftBin6} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len6:16/big-unsigned, MK3:Len6/binary, MapBin1/binary>> = MapBin, {MV3, MapBin2} = decodeRec(53, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK3, MV3, MapAcc)) end)(Len5, LeftBin5, #{}),
	<<Len7:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V4, LeftBin8} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len8:16/big-unsigned, MK4:Len8/binary, MapBin1/binary>> = MapBin, {MV4, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK4, MV4, MapAcc)) end)(Len7, LeftBin7, #{}),
	<<Len9:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V5, LeftBin10} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len10:16/big-unsigned, MK5:Len10/binary, MapBin1/binary>> = MapBin, <<Len11:16/big-unsigned, MV5:Len11/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK5, MV5, MapAcc)) end)(Len9, LeftBin9, #{}),
	{benchHer, {tBenchMap, V1, V2, V3, V4, V5}};
decodeBin(57, LeftBin0) ->
	<<V1:32/big-signed, LeftBin1/binary>> = LeftBin0,
	<<OneofTag1:8/big-unsigned, LeftBin2/binary>> = LeftBin1,
	case OneofTag1 of
		0 ->
			V2 = undefined,
			LeftBin3 = LeftBin2;
		1 ->
			<<TemV2:32/big-signed, LeftBin3/binary>> = LeftBin2,
			V2 = {gold, TemV2};
		2 ->
			<<Len1:16/big-unsigned, TemV2:Len1/binary, LeftBin3/binary>> = LeftBin2,
			V2 = {coupon, TemV2};
		3 ->
			{TemV2, LeftBin3} = decodeRec(53, LeftBin2),
			V2 = {leaf, TemV2};
		4 ->
			{TemV2, LeftBin3} = decodeRec(2, LeftBin2),
			V2 = {phone, TemV2};
		_ ->
			V2 = undefined,
			LeftBin3 = LeftBin2,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<OneofTag2:8/big-unsigned, LeftBin4/binary>> = LeftBin3,
	case OneofTag2 of
		0 ->
			V3 = undefined,
			LeftBin5 = LeftBin4;
		1 ->
			<<TemV3:32/big-signed, LeftBin5/binary>> = LeftBin4,
			V3 = {code, TemV3};
		2 ->
			<<Len2:16/big-unsigned, TemV3:Len2/binary, LeftBin5/binary>> = LeftBin4,
			V3 = {note, TemV3};
		_ ->
			V3 = undefined,
			LeftBin5 = LeftBin4,
			throw({invalid_oneof_tag, OneofTag2})
	end,
	<<OneofTag3:8/big-unsigned, LeftBin6/binary>> = LeftBin5,
	case OneofTag3 of
		0 ->
			V4 = undefined,
			LeftBin7 = LeftBin6;
		1 ->
			<<Len3:16/big-unsigned, TemV4:Len3/binary, LeftBin7/binary>> = LeftBin6,
			V4 = {raw, TemV4};
		2 ->
			<<Len4:16/big-unsigned, TemV4:Len4/binary, LeftBin7/binary>> = LeftBin6,
			V4 = {text, TemV4};
		3 ->
			{TemV4, LeftBin7} = decodeRec(53, LeftBin6),
			V4 = {blob, TemV4};
		_ ->
			V4 = undefined,
			LeftBin7 = LeftBin6,
			throw({invalid_oneof_tag, OneofTag3})
	end,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len5:16/big-unsigned, TemStrV5:Len5/binary, LeftBin8/binary>> = LeftBin7,
	case Len5 < ?BinaryShareSize of
		true ->
			V5 = TemStrV5;
		_ ->
			case RefSize / Len5 > ?BinaryCopyRatio of
				true ->
					V5 = binary:copy(TemStrV5);
				_ ->
					V5 = TemStrV5
			end
	end,
	{benchHer, {tBenchOneof, V1, V2, V3, V4, V5}};
decodeBin(58, LeftBin0) ->
	<<IsUndef1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	case IsUndef1 of
		0 ->
			V1 = undefined,
			LeftBin2 = LeftBin1 ;
		_ ->
			{V1, LeftBin2} = decodeRec(53, LeftBin1)
	end,
	<<IsUndef2:8/big-unsigned, LeftBin3/binary>> = LeftBin2,
	case IsUndef2 of
		0 ->
			V2 = undefined,
			LeftBin4 = LeftBin3 ;
		_ ->
			{V2, LeftBin4} = decodeRec(2, LeftBin3)
	end,
	<<IsUndef3:8/big-unsigned, LeftBin5/binary>> = LeftBin4,
	case IsUndef3 of
		0 ->
			V3 = undefined,
			LeftBin6 = LeftBin5 ;
		_ ->
			{V3, LeftBin6} = decodeRec(41, LeftBin5)
	end,
	<<Len1:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V4, LeftBin8} = deRecordList(Len1, 53, LeftBin7, []),
	<<Len2:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V5, LeftBin10} = deRecordList(Len2, 2, LeftBin9, []),
	{benchHer, {tBenchNested, V1, V2, V3, V4, V5}};
decodeBin(59, LeftBin0) ->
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
	<<IsUndef1:8/big-unsigned, LeftBin3/binary>> = LeftBin2,
	case IsUndef1 of
		0 ->
			V3 = undefined,
			LeftBin4 = LeftBin3 ;
		_ ->
			{V3, LeftBin4} = decodeRec(53, LeftBin3)
	end,
	<<Len2:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V4, LeftBin6} = deRecordList(Len2, 53, LeftBin5, []),
	<<Len3:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	<<ListBin2:Len3/big-binary-unit:32, LeftBin8/binary>> = LeftBin7,
	V5 = [TemV || <<TemV:32/big-signed>> <= ListBin2],
	<<Len4:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V6, LeftBin10} = deStringList(Len4, LeftBin9, RefSize, []),
	<<Len5:16/big-unsigned, LeftBin11/binary>> = LeftBin10,
	{V7, LeftBin12} = deStringList(Len5, LeftBin11, RefSize, []),
	<<Len6:16/big-unsigned, LeftBin13/binary>> = LeftBin12,
	{V8, LeftBin14} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len7:16/big-unsigned, MK8:Len7/binary, MapBin1/binary>> = MapBin, <<MV8:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK8, MV8, MapAcc)) end)(Len6, LeftBin13, #{}),
	<<Len8:16/big-unsigned, LeftBin15/binary>> = LeftBin14,
	{V9, LeftBin16} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK9:32/big-signed, MapBin1/binary>> = MapBin, <<Len9:16/big-unsigned, MV9:Len9/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK9, MV9, MapAcc)) end)(Len8, LeftBin15, #{}),
	<<Len10:16/big-unsigned, LeftBin17/binary>> = LeftBin16,
	{V10, LeftBin18} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len11:16/big-unsigned, MK10:Len11/binary, MapBin1/binary>> = MapBin, {MV10, MapBin2} = decodeRec(53, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK10, MV10, MapAcc)) end)(Len10, LeftBin17, #{}),
	<<Len12:16/big-unsigned, LeftBin19/binary>> = LeftBin18,
	{V11, LeftBin20} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len13:16/big-unsigned, MK11:Len13/binary, MapBin1/binary>> = MapBin, {MV11, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK11, MV11, MapAcc)) end)(Len12, LeftBin19, #{}),
	<<OneofTag1:8/big-unsigned, LeftBin21/binary>> = LeftBin20,
	case OneofTag1 of
		0 ->
			V12 = undefined,
			LeftBin22 = LeftBin21;
		1 ->
			<<TemV12:32/big-signed, LeftBin22/binary>> = LeftBin21,
			V12 = {gold, TemV12};
		2 ->
			<<Len14:16/big-unsigned, TemV12:Len14/binary, LeftBin22/binary>> = LeftBin21,
			V12 = {coupon, TemV12};
		3 ->
			{TemV12, LeftBin22} = decodeRec(53, LeftBin21),
			V12 = {leaf, TemV12};
		4 ->
			{TemV12, LeftBin22} = decodeRec(2, LeftBin21),
			V12 = {phone, TemV12};
		_ ->
			V12 = undefined,
			LeftBin22 = LeftBin21,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<OneofTag2:8/big-unsigned, LeftBin23/binary>> = LeftBin22,
	case OneofTag2 of
		0 ->
			V13 = undefined,
			LeftBin24 = LeftBin23;
		1 ->
			<<TemV13:32/big-signed, LeftBin24/binary>> = LeftBin23,
			V13 = {code, TemV13};
		2 ->
			<<Len15:16/big-unsigned, TemV13:Len15/binary, LeftBin24/binary>> = LeftBin23,
			V13 = {note, TemV13};
		_ ->
			V13 = undefined,
			LeftBin24 = LeftBin23,
			throw({invalid_oneof_tag, OneofTag2})
	end,
	<<Len16:16/big-unsigned, TemStrV14:Len16/binary, LeftBin25/binary>> = LeftBin24,
	case Len16 < ?BinaryShareSize of
		true ->
			V14 = TemStrV14;
		_ ->
			case RefSize / Len16 > ?BinaryCopyRatio of
				true ->
					V14 = binary:copy(TemStrV14);
				_ ->
					V14 = TemStrV14
			end
	end,
	<<Len17:16/big-unsigned, LeftBin26/binary>> = LeftBin25,
	{V15, LeftBin27} = deRecordList(Len17, 41, LeftBin26, []),
	{benchHer, {tBenchHeavy, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15}};
decodeBin(_, _) ->
	{undefinedHer, {}}.

