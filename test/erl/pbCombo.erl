%% genProto 自动生成, 请勿手动修改 | 内容指纹 b59f1ac3
-module(pbCombo).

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
encodeIol(comboLeaf, {_, V1, V2}) ->
	[<<41:16/big-unsigned>>, ?int32(V1), ?string(V2)];
encodeIol(comboNode, {_, V1, V2, V3}) ->
	[<<42:16/big-unsigned>>, ?record(V1), ?list_record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), ?int32(MV3)] || MK3 := MV3 <- V3]] end)];
encodeIol(comboWrap, {_, V1, V2, V3}) ->
	[<<43:16/big-unsigned>>, ?string(V1), ?record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?int32(MK3), ?string(MV3)] || MK3 := MV3 <- V3]] end)];
encodeIol(tMapMatrix, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10}) ->
	[<<44:16/big-unsigned>>, (case V1 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V1)):16/big>>, [ [?string(MK1), ?int32(MV1)] || MK1 := MV1 <- V1]] end), (case V2 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V2)):16/big>>, [ [?int32(MK2), ?string(MV2)] || MK2 := MV2 <- V2]] end), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), ?string(MV3)] || MK3 := MV3 <- V3]] end), (case V4 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V4)):16/big>>, [ [?int32(MK4), ?int32(MV4)] || MK4 := MV4 <- V4]] end), (case V5 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V5)):16/big>>, [ [?int64(MK5), ?int32(MV5)] || MK5 := MV5 <- V5]] end), (case V6 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V6)):16/big>>, [ [?uint32(MK6), ?string(MV6)] || MK6 := MV6 <- V6]] end), (case V7 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V7)):16/big>>, [ [?string(MK7), ?binary(MV7)] || MK7 := MV7 <- V7]] end), (case V8 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V8)):16/big>>, [ [?int32(MK8), ?binary(MV8)] || MK8 := MV8 <- V8]] end), (case V9 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V9)):16/big>>, [ [?string(MK9), subEncode(MV9)] || MK9 := MV9 <- V9]] end), (case V10 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V10)):16/big>>, [ [?int32(MK10), subEncode(MV10)] || MK10 := MV10 <- V10]] end)];
encodeIol(tListMatrix, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24, V25}) ->
	[<<45:16/big-unsigned>>, ?list_bool(V1), ?list_int8(V2), ?list_uint8(V3), ?list_int16(V4), ?list_uint16(V5), ?list_int32(V6), ?list_uint32(V7), ?list_int64(V8), ?list_uint64(V9), ?list_integer(V10), ?list_number(V11), ?list_float(V12), ?list_double(V13), ?list_string(V14), ?list_binary(V15), ?list_record(V16), ?list_record(V17), ?list_record(V18), ?list_record(V19), ?list_int32(V20), ?list_int32(V21), ?list_int32(V22), (case V23 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V23)):16/big>>, [ [?string(MK23), ?int32(MV23)] || MK23 := MV23 <- V23]] end), (case V24 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V24)):16/big>>, [ [?string(MK24), ?int32(MV24)] || MK24 := MV24 <- V24]] end), (case V25 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V25)):16/big>>, [ [?string(MK25), ?int32(MV25)] || MK25 := MV25 <- V25]] end)];
encodeIol(tOneofMatrix, {_, V1}) ->
	[<<46:16/big-unsigned>>, (case V1 of undefined -> <<0:8>>; {flag, OV1} -> [<<1:8>>, ?bool(OV1)]; {num, OV2} -> [<<2:8>>, ?int32(OV2)]; {text, OV3} -> [<<3:8>>, ?string(OV3)]; {raw, OV4} -> [<<4:8>>, ?binary(OV4)]; {phone, OV5} -> [<<5:8>>, subEncode(OV5)]; {leaf, OV6} -> [<<6:8>>, subEncode(OV6)]; {node, OV7} -> [<<7:8>>, subEncode(OV7)]; {ids, OV8} -> [<<8:8>>, ?list_int32(OV8)]; {tags, OV9} -> [<<9:8>>, ?list_string(OV9)]; _ -> throw({invalid_oneof, V1}) end)];
encodeIol(tNestDeep, {_, V1, V2, V3, V4, V5, V6}) ->
	[<<47:16/big-unsigned>>, (case V1 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V1)):16/big>>, [ [?string(MK1), subEncode(MV1)] || MK1 := MV1 <- V1]] end), ?record(V2), (case V3 of undefined -> <<0:8>>; {as_node, OV1} -> [<<1:8>>, subEncode(OV1)]; {as_leaf, OV2} -> [<<2:8>>, subEncode(OV2)]; _ -> throw({invalid_oneof, V3}) end), ?list_record(V4), ?list_record(V5), ?list_record(V6)];
encodeIol(tInterleave, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18}) ->
	[<<48:16/big-unsigned>>, ?int32(V1), ?string(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), ?int32(MV3)] || MK3 := MV3 <- V3]] end), ?list_int32(V4), (case V5 of undefined -> <<0:8>>; {a, OV1} -> [<<1:8>>, ?int32(OV1)]; {b, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V5}) end), ?int32(V6), ?string(V7), (case V8 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V8)):16/big>>, [ [?string(MK8), ?int32(MV8)] || MK8 := MV8 <- V8]] end), ?list_int32(V9), (case V10 of undefined -> <<0:8>>; {a, OV1} -> [<<1:8>>, ?int32(OV1)]; {b, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V10}) end), ?int32(V11), ?string(V12), (case V13 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V13)):16/big>>, [ [?string(MK13), ?int32(MV13)] || MK13 := MV13 <- V13]] end), ?list_int32(V14), (case V15 of undefined -> <<0:8>>; {a, OV1} -> [<<1:8>>, ?int32(OV1)]; {b, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V15}) end), ?binary(V16), ?binary(V17), ?binary(V18)];
encodeIol(tMultiOneof, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9}) ->
	[<<49:16/big-unsigned>>, (case V1 of undefined -> <<0:8>>; {x, OV1} -> [<<1:8>>, ?int32(OV1)]; {y, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V1}) end), ?int32(V2), (case V3 of undefined -> <<0:8>>; {x, OV1} -> [<<1:8>>, ?int32(OV1)]; {y, OV2} -> [<<2:8>>, ?string(OV2)]; {z, OV3} -> [<<3:8>>, ?binary(OV3)]; _ -> throw({invalid_oneof, V3}) end), ?int32(V4), (case V5 of undefined -> <<0:8>>; {x, OV1} -> [<<1:8>>, ?int32(OV1)]; {p, OV2} -> [<<2:8>>, subEncode(OV2)]; _ -> throw({invalid_oneof, V5}) end), ?int32(V6), (case V7 of undefined -> <<0:8>>; {l, OV1} -> [<<1:8>>, subEncode(OV1)]; {ids, OV2} -> [<<2:8>>, ?list_int32(OV2)]; _ -> throw({invalid_oneof, V7}) end), ?int32(V8), (case V9 of undefined -> <<0:8>>; {s, OV1} -> [<<1:8>>, ?string(OV1)]; {x, OV2} -> [<<2:8>>, ?int32(OV2)]; _ -> throw({invalid_oneof, V9}) end)];
encodeIol(tEmptyEdge, {_, V1, V2, V3, V4, V5, V6, V7, V8}) ->
	[<<50:16/big-unsigned>>, (case V1 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V1)):16/big>>, [ [?string(MK1), ?int32(MV1)] || MK1 := MV1 <- V1]] end), ?list_int32(V2), ?list_string(V3), ?binary(V4), ?string(V5), (case V6 of undefined -> <<0:8>>; {x, OV1} -> [<<1:8>>, ?int32(OV1)]; {y, OV2} -> [<<2:8>>, ?string(OV2)]; _ -> throw({invalid_oneof, V6}) end), ?record(V7), ?record(V8)];
encodeIol(tScalarRun, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9}) ->
	[<<51:16/big-unsigned>>, ?int32(V1), ?int32(V2), ?int32(V3), ?string(V4), ?string(V5), ?string(V6), (case V7 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V7)):16/big>>, [ [?string(MK7), ?int32(MV7)] || MK7 := MV7 <- V7]] end), (case V8 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V8)):16/big>>, [ [?string(MK8), ?int32(MV8)] || MK8 := MV8 <- V8]] end), (case V9 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V9)):16/big>>, [ [?string(MK9), ?int32(MV9)] || MK9 := MV9 <- V9]] end)];
encodeIol(tRepeatAll, {_, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24, V25, V26, V27, V28, V29, V30, V31, V32, V33, V34, V35, V36, V37, V38, V39, V40, V41, V42, V43, V44, V45, V46, V47, V48, V49, V50, V51, V52, V53, V54, V55, V56, V57, V58, V59, V60, V61, V62, V63, V64, V65, V66, V67, V68, V69, V70, V71, V72, V73, V74, V75, V76, V77, V78, V79, V80, V81, V82, V83, V84, V85, V86, V87, V88, V89, V90, V91, V92, V93, V94, V95, V96, V97, V98, V99, V100, V101, V102, V103, V104, V105, V106, V107, V108, V109, V110, V111, V112, V113, V114, V115, V116, V117, V118, V119, V120, V121, V122, V123, V124, V125, V126, V127}) ->
	[<<52:16/big-unsigned>>, ?bool(V1), ?bool(V2), ?bool(V3), ?int32(V4), ?int32(V5), ?int32(V6), ?string(V7), ?int32(V8), ?int8(V9), ?int8(V10), ?uint8(V11), ?int8(V12), ?uint8(V13), ?uint8(V14), ?int16(V15), ?int16(V16), ?int16(V17), ?uint16(V18), ?string(V19), ?uint16(V20), ?uint16(V21), ?int32(V22), ?int32(V23), ?int32(V24), ?uint32(V25), ?uint32(V26), ?uint32(V27), ?int64(V28), ?int64(V29), ?string(V30), ?int64(V31), ?uint64(V32), ?uint64(V33), ?uint64(V34), ?integer(V35), ?integer(V36), ?integer(V37), ?number(V38), ?string(V39), ?number(V40), ?number(V41), ?float(V42), ?float(V43), ?float(V44), ?double(V45), ?double(V46), ?double(V47), ?string(V48), ?string(V49), ?string(V50), ?int32(V51), ?string(V52), ?binary(V53), ?binary(V54), ?binary(V55), ?record(V56), ?record(V57), ?record(V58), ?list_int32(V59), ?list_int32(V60), ?list_int32(V61), ?list_string(V62), ?int32(V63), ?list_string(V64), ?list_string(V65), ?list_binary(V66), ?list_binary(V67), ?list_binary(V68), ?list_bool(V69), ?list_bool(V70), ?list_bool(V71), ?list_integer(V72), ?list_integer(V73), ?list_integer(V74), ?list_number(V75), ?list_number(V76), ?list_number(V77), ?list_record(V78), ?list_record(V79), ?string(V80), ?list_record(V81), ?list_record(V82), ?list_record(V83), ?list_record(V84), (case V85 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V85)):16/big>>, [ [?string(MK85), ?int32(MV85)] || MK85 := MV85 <- V85]] end), (case V86 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V86)):16/big>>, [ [?string(MK86), ?int32(MV86)] || MK86 := MV86 <- V86]] end), (case V87 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V87)):16/big>>, [ [?string(MK87), ?int32(MV87)] || MK87 := MV87 <- V87]] end), (case V88 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V88)):16/big>>, [ [?int32(MK88), ?string(MV88)] || MK88 := MV88 <- V88]] end), ?int32(V89), (case V90 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V90)):16/big>>, [ [?int32(MK90), ?string(MV90)] || MK90 := MV90 <- V90]] end), (case V91 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V91)):16/big>>, [ [?int32(MK91), ?string(MV91)] || MK91 := MV91 <- V91]] end), (case V92 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V92)):16/big>>, [ [?string(MK92), ?string(MV92)] || MK92 := MV92 <- V92]] end), (case V93 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V93)):16/big>>, [ [?string(MK93), ?string(MV93)] || MK93 := MV93 <- V93]] end), (case V94 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V94)):16/big>>, [ [?string(MK94), ?string(MV94)] || MK94 := MV94 <- V94]] end), (case V95 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V95)):16/big>>, [ [?int32(MK95), ?int32(MV95)] || MK95 := MV95 <- V95]] end), (case V96 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V96)):16/big>>, [ [?int32(MK96), ?int32(MV96)] || MK96 := MV96 <- V96]] end), (case V97 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V97)):16/big>>, [ [?int32(MK97), ?int32(MV97)] || MK97 := MV97 <- V97]] end), (case V98 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V98)):16/big>>, [ [?string(MK98), ?binary(MV98)] || MK98 := MV98 <- V98]] end), (case V99 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V99)):16/big>>, [ [?string(MK99), ?binary(MV99)] || MK99 := MV99 <- V99]] end), (case V100 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V100)):16/big>>, [ [?string(MK100), ?binary(MV100)] || MK100 := MV100 <- V100]] end), (case V101 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V101)):16/big>>, [ [?int32(MK101), ?binary(MV101)] || MK101 := MV101 <- V101]] end), (case V102 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V102)):16/big>>, [ [?int32(MK102), ?binary(MV102)] || MK102 := MV102 <- V102]] end), (case V103 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V103)):16/big>>, [ [?int32(MK103), ?binary(MV103)] || MK103 := MV103 <- V103]] end), (case V104 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V104)):16/big>>, [ [?string(MK104), subEncode(MV104)] || MK104 := MV104 <- V104]] end), (case V105 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V105)):16/big>>, [ [?string(MK105), subEncode(MV105)] || MK105 := MV105 <- V105]] end), (case V106 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V106)):16/big>>, [ [?string(MK106), subEncode(MV106)] || MK106 := MV106 <- V106]] end), (case V107 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V107)):16/big>>, [ [?int32(MK107), subEncode(MV107)] || MK107 := MV107 <- V107]] end), (case V108 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V108)):16/big>>, [ [?int32(MK108), subEncode(MV108)] || MK108 := MV108 <- V108]] end), (case V109 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V109)):16/big>>, [ [?int32(MK109), subEncode(MV109)] || MK109 := MV109 <- V109]] end), (case V110 of undefined -> <<0:8>>; {gold, OV1} -> [<<1:8>>, ?int32(OV1)]; {coupon, OV2} -> [<<2:8>>, ?string(OV2)]; {voucher, OV3} -> [<<3:8>>, ?binary(OV3)]; _ -> throw({invalid_oneof, V110}) end), ?int32(V111), (case V112 of undefined -> <<0:8>>; {gold, OV1} -> [<<1:8>>, ?int32(OV1)]; {coupon, OV2} -> [<<2:8>>, ?string(OV2)]; {phone, OV3} -> [<<3:8>>, subEncode(OV3)]; _ -> throw({invalid_oneof, V112}) end), ?string(V113), (case V114 of undefined -> <<0:8>>; {gold, OV1} -> [<<1:8>>, ?int32(OV1)]; {leaf, OV2} -> [<<2:8>>, subEncode(OV2)]; {ids, OV3} -> [<<3:8>>, ?list_int32(OV3)]; _ -> throw({invalid_oneof, V114}) end), ?record(V115), ?record(V116), ?string(V117), ?record(V118), ?record(V119), ?record(V120), ?record(V121), ?record(V122), ?record(V123), ?record(V124), ?record(V125), ?record(V126), ?record(V127)];
encodeIol(_, _) ->
	[].

subEncode(RecMsg) ->
	subEncode(erlang:element(1, RecMsg), RecMsg).

subEncode(comboLeaf, {_, V1, V2}) ->
	[?int32(V1), ?string(V2)];
subEncode(comboNode, {_, V1, V2, V3}) ->
	[?record(V1), ?list_record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?string(MK3), ?int32(MV3)] || MK3 := MV3 <- V3]] end)];
subEncode(comboWrap, {_, V1, V2, V3}) ->
	[?string(V1), ?record(V2), (case V3 of undefined -> [<<0:16/big>>]; _ -> [<<(map_size(V3)):16/big>>, [ [?int32(MK3), ?string(MV3)] || MK3 := MV3 <- V3]] end)];
subEncode(Name, Tuple) ->
	protoMsg:subEncode(Name, Tuple).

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
decodeRec(MsgId, Bin) ->
	protoMsg:decodeRec(MsgId, Bin).

decodeBin(41, LeftBin0) ->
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
	{comboHer, {comboLeaf, V1, V2}};
decodeBin(42, LeftBin0) ->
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
	{comboHer, {comboNode, V1, V2, V3}};
decodeBin(43, LeftBin0) ->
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
	{comboHer, {comboWrap, V1, V2, V3}};
decodeBin(44, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	{V1, LeftBin2} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len2:16/big-unsigned, MK1:Len2/binary, MapBin1/binary>> = MapBin, <<MV1:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK1, MV1, MapAcc)) end)(Len1, LeftBin1, #{}),
	<<Len3:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	{V2, LeftBin4} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK2:32/big-signed, MapBin1/binary>> = MapBin, <<Len4:16/big-unsigned, MV2:Len4/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK2, MV2, MapAcc)) end)(Len3, LeftBin3, #{}),
	<<Len5:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V3, LeftBin6} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len6:16/big-unsigned, MK3:Len6/binary, MapBin1/binary>> = MapBin, <<Len7:16/big-unsigned, MV3:Len7/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK3, MV3, MapAcc)) end)(Len5, LeftBin5, #{}),
	<<Len8:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V4, LeftBin8} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK4:32/big-signed, MapBin1/binary>> = MapBin, <<MV4:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK4, MV4, MapAcc)) end)(Len8, LeftBin7, #{}),
	<<Len9:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V5, LeftBin10} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK5:64/big-signed, MapBin1/binary>> = MapBin, <<MV5:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK5, MV5, MapAcc)) end)(Len9, LeftBin9, #{}),
	<<Len10:16/big-unsigned, LeftBin11/binary>> = LeftBin10,
	{V6, LeftBin12} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK6:32/big-unsigned, MapBin1/binary>> = MapBin, <<Len11:16/big-unsigned, MV6:Len11/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK6, MV6, MapAcc)) end)(Len10, LeftBin11, #{}),
	<<Len12:16/big-unsigned, LeftBin13/binary>> = LeftBin12,
	{V7, LeftBin14} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len13:16/big-unsigned, MK7:Len13/binary, MapBin1/binary>> = MapBin, <<Len14:16/big-unsigned, MV7:Len14/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK7, MV7, MapAcc)) end)(Len12, LeftBin13, #{}),
	<<Len15:16/big-unsigned, LeftBin15/binary>> = LeftBin14,
	{V8, LeftBin16} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK8:32/big-signed, MapBin1/binary>> = MapBin, <<Len16:16/big-unsigned, MV8:Len16/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK8, MV8, MapAcc)) end)(Len15, LeftBin15, #{}),
	<<Len17:16/big-unsigned, LeftBin17/binary>> = LeftBin16,
	{V9, LeftBin18} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len18:16/big-unsigned, MK9:Len18/binary, MapBin1/binary>> = MapBin, {MV9, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK9, MV9, MapAcc)) end)(Len17, LeftBin17, #{}),
	<<Len19:16/big-unsigned, LeftBin19/binary>> = LeftBin18,
	{V10, LeftBin20} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK10:32/big-signed, MapBin1/binary>> = MapBin, {MV10, MapBin2} = decodeRec(41, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK10, MV10, MapAcc)) end)(Len19, LeftBin19, #{}),
	{comboHer, {tMapMatrix, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10}};
decodeBin(45, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	<<ListBin1:Len1/big-binary-unit:8, LeftBin2/binary>> = LeftBin1,
	V1 = [TemV =:= 1 || <<TemV:8/big-unsigned>> <= ListBin1],
	<<Len2:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	<<ListBin2:Len2/big-binary-unit:8, LeftBin4/binary>> = LeftBin3,
	V2 = [TemV || <<TemV:8/big-signed>> <= ListBin2],
	<<Len3:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	<<ListBin3:Len3/big-binary-unit:8, LeftBin6/binary>> = LeftBin5,
	V3 = [TemV || <<TemV:8/big-unsigned>> <= ListBin3],
	<<Len4:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	<<ListBin4:Len4/big-binary-unit:16, LeftBin8/binary>> = LeftBin7,
	V4 = [TemV || <<TemV:16/big-signed>> <= ListBin4],
	<<Len5:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	<<ListBin5:Len5/big-binary-unit:16, LeftBin10/binary>> = LeftBin9,
	V5 = [TemV || <<TemV:16/big-unsigned>> <= ListBin5],
	<<Len6:16/big-unsigned, LeftBin11/binary>> = LeftBin10,
	<<ListBin6:Len6/big-binary-unit:32, LeftBin12/binary>> = LeftBin11,
	V6 = [TemV || <<TemV:32/big-signed>> <= ListBin6],
	<<Len7:16/big-unsigned, LeftBin13/binary>> = LeftBin12,
	<<ListBin7:Len7/big-binary-unit:32, LeftBin14/binary>> = LeftBin13,
	V7 = [TemV || <<TemV:32/big-unsigned>> <= ListBin7],
	<<Len8:16/big-unsigned, LeftBin15/binary>> = LeftBin14,
	<<ListBin8:Len8/big-binary-unit:64, LeftBin16/binary>> = LeftBin15,
	V8 = [TemV || <<TemV:64/big-signed>> <= ListBin8],
	<<Len9:16/big-unsigned, LeftBin17/binary>> = LeftBin16,
	<<ListBin9:Len9/big-binary-unit:64, LeftBin18/binary>> = LeftBin17,
	V9 = [TemV || <<TemV:64/big-unsigned>> <= ListBin9],
	<<Len10:16/big-unsigned, LeftBin19/binary>> = LeftBin18,
	{V10, LeftBin20} = deIntegerList(Len10, LeftBin19, []),
	<<Len11:16/big-unsigned, LeftBin21/binary>> = LeftBin20,
	{V11, LeftBin22} = deNumberList(Len11, LeftBin21, []),
	<<Len12:16/big-unsigned, LeftBin23/binary>> = LeftBin22,
	<<ListBin12:Len12/big-binary-unit:32, LeftBin24/binary>> = LeftBin23,
	V12 = [TemV || <<TemV:32/big-float>> <= ListBin12],
	<<Len13:16/big-unsigned, LeftBin25/binary>> = LeftBin24,
	<<ListBin13:Len13/big-binary-unit:64, LeftBin26/binary>> = LeftBin25,
	V13 = [TemV || <<TemV:64/big-float>> <= ListBin13],
	<<Len14:16/big-unsigned, LeftBin27/binary>> = LeftBin26,
	RefSize = binary:referenced_byte_size(LeftBin0),
	{V14, LeftBin28} = deStringList(Len14, LeftBin27, RefSize, []),
	<<Len15:16/big-unsigned, LeftBin29/binary>> = LeftBin28,
	{V15, LeftBin30} = deStringList(Len15, LeftBin29, RefSize, []),
	<<Len16:16/big-unsigned, LeftBin31/binary>> = LeftBin30,
	{V16, LeftBin32} = deRecordList(Len16, 5, LeftBin31, []),
	<<Len17:16/big-unsigned, LeftBin33/binary>> = LeftBin32,
	{V17, LeftBin34} = deRecordList(Len17, 2, LeftBin33, []),
	<<Len18:16/big-unsigned, LeftBin35/binary>> = LeftBin34,
	{V18, LeftBin36} = deRecordList(Len18, 41, LeftBin35, []),
	<<Len19:16/big-unsigned, LeftBin37/binary>> = LeftBin36,
	{V19, LeftBin38} = deRecordList(Len19, 42, LeftBin37, []),
	<<Len20:16/big-unsigned, LeftBin39/binary>> = LeftBin38,
	<<ListBin20:Len20/big-binary-unit:32, LeftBin40/binary>> = LeftBin39,
	V20 = [TemV || <<TemV:32/big-signed>> <= ListBin20],
	<<Len21:16/big-unsigned, LeftBin41/binary>> = LeftBin40,
	<<ListBin21:Len21/big-binary-unit:32, LeftBin42/binary>> = LeftBin41,
	V21 = [TemV || <<TemV:32/big-signed>> <= ListBin21],
	<<Len22:16/big-unsigned, LeftBin43/binary>> = LeftBin42,
	<<ListBin22:Len22/big-binary-unit:32, LeftBin44/binary>> = LeftBin43,
	V22 = [TemV || <<TemV:32/big-signed>> <= ListBin22],
	<<Len23:16/big-unsigned, LeftBin45/binary>> = LeftBin44,
	{V23, LeftBin46} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len24:16/big-unsigned, MK23:Len24/binary, MapBin1/binary>> = MapBin, <<MV23:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK23, MV23, MapAcc)) end)(Len23, LeftBin45, #{}),
	<<Len25:16/big-unsigned, LeftBin47/binary>> = LeftBin46,
	{V24, LeftBin48} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len26:16/big-unsigned, MK24:Len26/binary, MapBin1/binary>> = MapBin, <<MV24:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK24, MV24, MapAcc)) end)(Len25, LeftBin47, #{}),
	<<Len27:16/big-unsigned, LeftBin49/binary>> = LeftBin48,
	{V25, LeftBin50} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len28:16/big-unsigned, MK25:Len28/binary, MapBin1/binary>> = MapBin, <<MV25:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK25, MV25, MapAcc)) end)(Len27, LeftBin49, #{}),
	{comboHer, {tListMatrix, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24, V25}};
decodeBin(46, LeftBin0) ->
	<<OneofTag1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	case OneofTag1 of
		0 ->
			V1 = undefined,
			LeftBin2 = LeftBin1;
		1 ->
			<<BoolTemV1:8/big-unsigned, LeftBin2/binary>> = LeftBin1, TemV1 = BoolTemV1 =:= 1,
			V1 = {flag, TemV1};
		2 ->
			<<TemV1:32/big-signed, LeftBin2/binary>> = LeftBin1,
			V1 = {num, TemV1};
		3 ->
			<<Len1:16/big-unsigned, TemV1:Len1/binary, LeftBin2/binary>> = LeftBin1,
			V1 = {text, TemV1};
		4 ->
			<<Len2:16/big-unsigned, TemV1:Len2/binary, LeftBin2/binary>> = LeftBin1,
			V1 = {raw, TemV1};
		5 ->
			{TemV1, LeftBin2} = decodeRec(2, LeftBin1),
			V1 = {phone, TemV1};
		6 ->
			{TemV1, LeftBin2} = decodeRec(41, LeftBin1),
			V1 = {leaf, TemV1};
		7 ->
			{TemV1, LeftBin2} = decodeRec(42, LeftBin1),
			V1 = {node, TemV1};
		8 ->
			<<Len3:16/big-unsigned, ListBin1/binary>> = LeftBin1, {TemV1, LeftBin2} = (fun DeL(0, __LB, __Acc) -> {lists:reverse(__Acc), __LB}; DeL(__N, LB0TemV1, __Acc) -> <<LETemV1:32/big-signed, LB1TemV1/binary>> = LB0TemV1, DeL(__N - 1, LB1TemV1, [LETemV1 | __Acc]) end)(Len3, ListBin1, []),
			V1 = {ids, TemV1};
		9 ->
			<<Len4:16/big-unsigned, ListBin2/binary>> = LeftBin1, {TemV1, LeftBin2} = (fun DeL(0, __LB, __Acc) -> {lists:reverse(__Acc), __LB}; DeL(__N, LB0TemV1, __Acc) -> <<Len5:16/big-unsigned, LETemV1:Len5/binary, LB1TemV1/binary>> = LB0TemV1, DeL(__N - 1, LB1TemV1, [LETemV1 | __Acc]) end)(Len4, ListBin2, []),
			V1 = {tags, TemV1};
		_ ->
			V1 = undefined,
			LeftBin2 = LeftBin1,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	{comboHer, {tOneofMatrix, V1}};
decodeBin(47, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	{V1, LeftBin2} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len2:16/big-unsigned, MK1:Len2/binary, MapBin1/binary>> = MapBin, {MV1, MapBin2} = decodeRec(41, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK1, MV1, MapAcc)) end)(Len1, LeftBin1, #{}),
	<<IsUndef1:8/big-unsigned, LeftBin3/binary>> = LeftBin2,
	case IsUndef1 of
		0 ->
			V2 = undefined,
			LeftBin4 = LeftBin3 ;
		_ ->
			{V2, LeftBin4} = decodeRec(43, LeftBin3)
	end,
	<<OneofTag1:8/big-unsigned, LeftBin5/binary>> = LeftBin4,
	case OneofTag1 of
		0 ->
			V3 = undefined,
			LeftBin6 = LeftBin5;
		1 ->
			{TemV3, LeftBin6} = decodeRec(42, LeftBin5),
			V3 = {as_node, TemV3};
		2 ->
			{TemV3, LeftBin6} = decodeRec(41, LeftBin5),
			V3 = {as_leaf, TemV3};
		_ ->
			V3 = undefined,
			LeftBin6 = LeftBin5,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<Len3:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V4, LeftBin8} = deRecordList(Len3, 43, LeftBin7, []),
	<<Len4:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V5, LeftBin10} = deRecordList(Len4, 43, LeftBin9, []),
	<<Len5:16/big-unsigned, LeftBin11/binary>> = LeftBin10,
	{V6, LeftBin12} = deRecordList(Len5, 43, LeftBin11, []),
	{comboHer, {tNestDeep, V1, V2, V3, V4, V5, V6}};
decodeBin(48, LeftBin0) ->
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
	<<Len2:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	{V3, LeftBin4} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len3:16/big-unsigned, MK3:Len3/binary, MapBin1/binary>> = MapBin, <<MV3:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK3, MV3, MapAcc)) end)(Len2, LeftBin3, #{}),
	<<Len4:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	<<ListBin1:Len4/big-binary-unit:32, LeftBin6/binary>> = LeftBin5,
	V4 = [TemV || <<TemV:32/big-signed>> <= ListBin1],
	<<OneofTag1:8/big-unsigned, LeftBin7/binary>> = LeftBin6,
	case OneofTag1 of
		0 ->
			V5 = undefined,
			LeftBin8 = LeftBin7;
		1 ->
			<<TemV5:32/big-signed, LeftBin8/binary>> = LeftBin7,
			V5 = {a, TemV5};
		2 ->
			<<Len5:16/big-unsigned, TemV5:Len5/binary, LeftBin8/binary>> = LeftBin7,
			V5 = {b, TemV5};
		_ ->
			V5 = undefined,
			LeftBin8 = LeftBin7,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<V6:32/big-signed, LeftBin9/binary>> = LeftBin8,
	<<Len6:16/big-unsigned, TemStrV7:Len6/binary, LeftBin10/binary>> = LeftBin9,
	case Len6 < ?BinaryShareSize of
		true ->
			V7 = TemStrV7;
		_ ->
			case RefSize / Len6 > ?BinaryCopyRatio of
				true ->
					V7 = binary:copy(TemStrV7);
				_ ->
					V7 = TemStrV7
			end
	end,
	<<Len7:16/big-unsigned, LeftBin11/binary>> = LeftBin10,
	{V8, LeftBin12} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len8:16/big-unsigned, MK8:Len8/binary, MapBin1/binary>> = MapBin, <<MV8:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK8, MV8, MapAcc)) end)(Len7, LeftBin11, #{}),
	<<Len9:16/big-unsigned, LeftBin13/binary>> = LeftBin12,
	<<ListBin2:Len9/big-binary-unit:32, LeftBin14/binary>> = LeftBin13,
	V9 = [TemV || <<TemV:32/big-signed>> <= ListBin2],
	<<OneofTag2:8/big-unsigned, LeftBin15/binary>> = LeftBin14,
	case OneofTag2 of
		0 ->
			V10 = undefined,
			LeftBin16 = LeftBin15;
		1 ->
			<<TemV10:32/big-signed, LeftBin16/binary>> = LeftBin15,
			V10 = {a, TemV10};
		2 ->
			<<Len10:16/big-unsigned, TemV10:Len10/binary, LeftBin16/binary>> = LeftBin15,
			V10 = {b, TemV10};
		_ ->
			V10 = undefined,
			LeftBin16 = LeftBin15,
			throw({invalid_oneof_tag, OneofTag2})
	end,
	<<V11:32/big-signed, LeftBin17/binary>> = LeftBin16,
	<<Len11:16/big-unsigned, TemStrV12:Len11/binary, LeftBin18/binary>> = LeftBin17,
	case Len11 < ?BinaryShareSize of
		true ->
			V12 = TemStrV12;
		_ ->
			case RefSize / Len11 > ?BinaryCopyRatio of
				true ->
					V12 = binary:copy(TemStrV12);
				_ ->
					V12 = TemStrV12
			end
	end,
	<<Len12:16/big-unsigned, LeftBin19/binary>> = LeftBin18,
	{V13, LeftBin20} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len13:16/big-unsigned, MK13:Len13/binary, MapBin1/binary>> = MapBin, <<MV13:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK13, MV13, MapAcc)) end)(Len12, LeftBin19, #{}),
	<<Len14:16/big-unsigned, LeftBin21/binary>> = LeftBin20,
	<<ListBin3:Len14/big-binary-unit:32, LeftBin22/binary>> = LeftBin21,
	V14 = [TemV || <<TemV:32/big-signed>> <= ListBin3],
	<<OneofTag3:8/big-unsigned, LeftBin23/binary>> = LeftBin22,
	case OneofTag3 of
		0 ->
			V15 = undefined,
			LeftBin24 = LeftBin23;
		1 ->
			<<TemV15:32/big-signed, LeftBin24/binary>> = LeftBin23,
			V15 = {a, TemV15};
		2 ->
			<<Len15:16/big-unsigned, TemV15:Len15/binary, LeftBin24/binary>> = LeftBin23,
			V15 = {b, TemV15};
		_ ->
			V15 = undefined,
			LeftBin24 = LeftBin23,
			throw({invalid_oneof_tag, OneofTag3})
	end,
	<<Len16:16/big-unsigned, TemStrV16:Len16/binary, LeftBin25/binary>> = LeftBin24,
	case Len16 < ?BinaryShareSize of
		true ->
			V16 = TemStrV16;
		_ ->
			case RefSize / Len16 > ?BinaryCopyRatio of
				true ->
					V16 = binary:copy(TemStrV16);
				_ ->
					V16 = TemStrV16
			end
	end,
	<<Len17:16/big-unsigned, TemStrV17:Len17/binary, LeftBin26/binary>> = LeftBin25,
	case Len17 < ?BinaryShareSize of
		true ->
			V17 = TemStrV17;
		_ ->
			case RefSize / Len17 > ?BinaryCopyRatio of
				true ->
					V17 = binary:copy(TemStrV17);
				_ ->
					V17 = TemStrV17
			end
	end,
	<<Len18:16/big-unsigned, TemStrV18:Len18/binary, LeftBin27/binary>> = LeftBin26,
	case Len18 < ?BinaryShareSize of
		true ->
			V18 = TemStrV18;
		_ ->
			case RefSize / Len18 > ?BinaryCopyRatio of
				true ->
					V18 = binary:copy(TemStrV18);
				_ ->
					V18 = TemStrV18
			end
	end,
	{comboHer, {tInterleave, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18}};
decodeBin(49, LeftBin0) ->
	<<OneofTag1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	case OneofTag1 of
		0 ->
			V1 = undefined,
			LeftBin2 = LeftBin1;
		1 ->
			<<TemV1:32/big-signed, LeftBin2/binary>> = LeftBin1,
			V1 = {x, TemV1};
		2 ->
			<<Len1:16/big-unsigned, TemV1:Len1/binary, LeftBin2/binary>> = LeftBin1,
			V1 = {y, TemV1};
		_ ->
			V1 = undefined,
			LeftBin2 = LeftBin1,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<V2:32/big-signed, LeftBin3/binary>> = LeftBin2,
	<<OneofTag2:8/big-unsigned, LeftBin4/binary>> = LeftBin3,
	case OneofTag2 of
		0 ->
			V3 = undefined,
			LeftBin5 = LeftBin4;
		1 ->
			<<TemV3:32/big-signed, LeftBin5/binary>> = LeftBin4,
			V3 = {x, TemV3};
		2 ->
			<<Len2:16/big-unsigned, TemV3:Len2/binary, LeftBin5/binary>> = LeftBin4,
			V3 = {y, TemV3};
		3 ->
			<<Len3:16/big-unsigned, TemV3:Len3/binary, LeftBin5/binary>> = LeftBin4,
			V3 = {z, TemV3};
		_ ->
			V3 = undefined,
			LeftBin5 = LeftBin4,
			throw({invalid_oneof_tag, OneofTag2})
	end,
	<<V4:32/big-signed, LeftBin6/binary>> = LeftBin5,
	<<OneofTag3:8/big-unsigned, LeftBin7/binary>> = LeftBin6,
	case OneofTag3 of
		0 ->
			V5 = undefined,
			LeftBin8 = LeftBin7;
		1 ->
			<<TemV5:32/big-signed, LeftBin8/binary>> = LeftBin7,
			V5 = {x, TemV5};
		2 ->
			{TemV5, LeftBin8} = decodeRec(2, LeftBin7),
			V5 = {p, TemV5};
		_ ->
			V5 = undefined,
			LeftBin8 = LeftBin7,
			throw({invalid_oneof_tag, OneofTag3})
	end,
	<<V6:32/big-signed, LeftBin9/binary>> = LeftBin8,
	<<OneofTag4:8/big-unsigned, LeftBin10/binary>> = LeftBin9,
	case OneofTag4 of
		0 ->
			V7 = undefined,
			LeftBin11 = LeftBin10;
		1 ->
			{TemV7, LeftBin11} = decodeRec(41, LeftBin10),
			V7 = {l, TemV7};
		2 ->
			<<Len4:16/big-unsigned, ListBin1/binary>> = LeftBin10, {TemV7, LeftBin11} = (fun DeL(0, __LB, __Acc) -> {lists:reverse(__Acc), __LB}; DeL(__N, LB0TemV7, __Acc) -> <<LETemV7:32/big-signed, LB1TemV7/binary>> = LB0TemV7, DeL(__N - 1, LB1TemV7, [LETemV7 | __Acc]) end)(Len4, ListBin1, []),
			V7 = {ids, TemV7};
		_ ->
			V7 = undefined,
			LeftBin11 = LeftBin10,
			throw({invalid_oneof_tag, OneofTag4})
	end,
	<<V8:32/big-signed, LeftBin12/binary>> = LeftBin11,
	<<OneofTag5:8/big-unsigned, LeftBin13/binary>> = LeftBin12,
	case OneofTag5 of
		0 ->
			V9 = undefined,
			LeftBin14 = LeftBin13;
		1 ->
			<<Len5:16/big-unsigned, TemV9:Len5/binary, LeftBin14/binary>> = LeftBin13,
			V9 = {s, TemV9};
		2 ->
			<<TemV9:32/big-signed, LeftBin14/binary>> = LeftBin13,
			V9 = {x, TemV9};
		_ ->
			V9 = undefined,
			LeftBin14 = LeftBin13,
			throw({invalid_oneof_tag, OneofTag5})
	end,
	{comboHer, {tMultiOneof, V1, V2, V3, V4, V5, V6, V7, V8, V9}};
decodeBin(50, LeftBin0) ->
	<<Len1:16/big-unsigned, LeftBin1/binary>> = LeftBin0,
	{V1, LeftBin2} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len2:16/big-unsigned, MK1:Len2/binary, MapBin1/binary>> = MapBin, <<MV1:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK1, MV1, MapAcc)) end)(Len1, LeftBin1, #{}),
	<<Len3:16/big-unsigned, LeftBin3/binary>> = LeftBin2,
	<<ListBin1:Len3/big-binary-unit:32, LeftBin4/binary>> = LeftBin3,
	V2 = [TemV || <<TemV:32/big-signed>> <= ListBin1],
	<<Len4:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	RefSize = binary:referenced_byte_size(LeftBin0),
	{V3, LeftBin6} = deStringList(Len4, LeftBin5, RefSize, []),
	<<Len5:16/big-unsigned, TemStrV4:Len5/binary, LeftBin7/binary>> = LeftBin6,
	case Len5 < ?BinaryShareSize of
		true ->
			V4 = TemStrV4;
		_ ->
			case RefSize / Len5 > ?BinaryCopyRatio of
				true ->
					V4 = binary:copy(TemStrV4);
				_ ->
					V4 = TemStrV4
			end
	end,
	<<Len6:16/big-unsigned, TemStrV5:Len6/binary, LeftBin8/binary>> = LeftBin7,
	case Len6 < ?BinaryShareSize of
		true ->
			V5 = TemStrV5;
		_ ->
			case RefSize / Len6 > ?BinaryCopyRatio of
				true ->
					V5 = binary:copy(TemStrV5);
				_ ->
					V5 = TemStrV5
			end
	end,
	<<OneofTag1:8/big-unsigned, LeftBin9/binary>> = LeftBin8,
	case OneofTag1 of
		0 ->
			V6 = undefined,
			LeftBin10 = LeftBin9;
		1 ->
			<<TemV6:32/big-signed, LeftBin10/binary>> = LeftBin9,
			V6 = {x, TemV6};
		2 ->
			<<Len7:16/big-unsigned, TemV6:Len7/binary, LeftBin10/binary>> = LeftBin9,
			V6 = {y, TemV6};
		_ ->
			V6 = undefined,
			LeftBin10 = LeftBin9,
			throw({invalid_oneof_tag, OneofTag1})
	end,
	<<IsUndef1:8/big-unsigned, LeftBin11/binary>> = LeftBin10,
	case IsUndef1 of
		0 ->
			V7 = undefined,
			LeftBin12 = LeftBin11 ;
		_ ->
			{V7, LeftBin12} = decodeRec(2, LeftBin11)
	end,
	<<IsUndef2:8/big-unsigned, LeftBin13/binary>> = LeftBin12,
	case IsUndef2 of
		0 ->
			V8 = undefined,
			LeftBin14 = LeftBin13 ;
		_ ->
			{V8, LeftBin14} = decodeRec(41, LeftBin13)
	end,
	{comboHer, {tEmptyEdge, V1, V2, V3, V4, V5, V6, V7, V8}};
decodeBin(51, LeftBin0) ->
	<<V1:32/big-signed, V2:32/big-signed, V3:32/big-signed, LeftBin1/binary>> = LeftBin0,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV4:Len1/binary, LeftBin2/binary>> = LeftBin1,
	case Len1 < ?BinaryShareSize of
		true ->
			V4 = TemStrV4;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V4 = binary:copy(TemStrV4);
				_ ->
					V4 = TemStrV4
			end
	end,
	<<Len2:16/big-unsigned, TemStrV5:Len2/binary, LeftBin3/binary>> = LeftBin2,
	case Len2 < ?BinaryShareSize of
		true ->
			V5 = TemStrV5;
		_ ->
			case RefSize / Len2 > ?BinaryCopyRatio of
				true ->
					V5 = binary:copy(TemStrV5);
				_ ->
					V5 = TemStrV5
			end
	end,
	<<Len3:16/big-unsigned, TemStrV6:Len3/binary, LeftBin4/binary>> = LeftBin3,
	case Len3 < ?BinaryShareSize of
		true ->
			V6 = TemStrV6;
		_ ->
			case RefSize / Len3 > ?BinaryCopyRatio of
				true ->
					V6 = binary:copy(TemStrV6);
				_ ->
					V6 = TemStrV6
			end
	end,
	<<Len4:16/big-unsigned, LeftBin5/binary>> = LeftBin4,
	{V7, LeftBin6} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len5:16/big-unsigned, MK7:Len5/binary, MapBin1/binary>> = MapBin, <<MV7:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK7, MV7, MapAcc)) end)(Len4, LeftBin5, #{}),
	<<Len6:16/big-unsigned, LeftBin7/binary>> = LeftBin6,
	{V8, LeftBin8} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len7:16/big-unsigned, MK8:Len7/binary, MapBin1/binary>> = MapBin, <<MV8:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK8, MV8, MapAcc)) end)(Len6, LeftBin7, #{}),
	<<Len8:16/big-unsigned, LeftBin9/binary>> = LeftBin8,
	{V9, LeftBin10} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len9:16/big-unsigned, MK9:Len9/binary, MapBin1/binary>> = MapBin, <<MV9:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK9, MV9, MapAcc)) end)(Len8, LeftBin9, #{}),
	{comboHer, {tScalarRun, V1, V2, V3, V4, V5, V6, V7, V8, V9}};
decodeBin(52, LeftBin0) ->
	<<Bool1:8/big-unsigned, LeftBin1/binary>> = LeftBin0,
	V1 = Bool1 =:= 1,
	<<Bool2:8/big-unsigned, LeftBin2/binary>> = LeftBin1,
	V2 = Bool2 =:= 1,
	<<Bool3:8/big-unsigned, LeftBin3/binary>> = LeftBin2,
	V3 = Bool3 =:= 1,
	<<V4:32/big-signed, V5:32/big-signed, V6:32/big-signed, LeftBin4/binary>> = LeftBin3,
	RefSize = binary:referenced_byte_size(LeftBin0),
	<<Len1:16/big-unsigned, TemStrV7:Len1/binary, LeftBin5/binary>> = LeftBin4,
	case Len1 < ?BinaryShareSize of
		true ->
			V7 = TemStrV7;
		_ ->
			case RefSize / Len1 > ?BinaryCopyRatio of
				true ->
					V7 = binary:copy(TemStrV7);
				_ ->
					V7 = TemStrV7
			end
	end,
	<<V8:32/big-signed, V9:8/big-signed, V10:8/big-signed, V11:8/big-unsigned, V12:8/big-signed, V13:8/big-unsigned, V14:8/big-unsigned, V15:16/big-signed, V16:16/big-signed, V17:16/big-signed, V18:16/big-unsigned, LeftBin6/binary>> = LeftBin5,
	<<Len2:16/big-unsigned, TemStrV19:Len2/binary, LeftBin7/binary>> = LeftBin6,
	case Len2 < ?BinaryShareSize of
		true ->
			V19 = TemStrV19;
		_ ->
			case RefSize / Len2 > ?BinaryCopyRatio of
				true ->
					V19 = binary:copy(TemStrV19);
				_ ->
					V19 = TemStrV19
			end
	end,
	<<V20:16/big-unsigned, V21:16/big-unsigned, V22:32/big-signed, V23:32/big-signed, V24:32/big-signed, V25:32/big-unsigned, V26:32/big-unsigned, V27:32/big-unsigned, V28:64/big-signed, V29:64/big-signed, LeftBin8/binary>> = LeftBin7,
	<<Len3:16/big-unsigned, TemStrV30:Len3/binary, LeftBin9/binary>> = LeftBin8,
	case Len3 < ?BinaryShareSize of
		true ->
			V30 = TemStrV30;
		_ ->
			case RefSize / Len3 > ?BinaryCopyRatio of
				true ->
					V30 = binary:copy(TemStrV30);
				_ ->
					V30 = TemStrV30
			end
	end,
	<<V31:64/big-signed, V32:64/big-unsigned, V33:64/big-unsigned, V34:64/big-unsigned, IntBits1:8, V35:IntBits1/big-signed, IntBits2:8, V36:IntBits2/big-signed, IntBits3:8, V37:IntBits3/big-signed, LeftBin10/binary>> = LeftBin9,
	<<NumBits1:8, LeftBin11/binary>> = LeftBin10,
	case NumBits1 of
		33-> 
			<<V38:32/big-float, LeftBin12/binary>> = LeftBin11;
		65 ->
			<<V38:64/big-float, LeftBin12/binary>> = LeftBin11;
		_ ->
			<<V38:NumBits1/big-signed, LeftBin12/binary>> = LeftBin11
	end,
	<<Len4:16/big-unsigned, TemStrV39:Len4/binary, LeftBin13/binary>> = LeftBin12,
	case Len4 < ?BinaryShareSize of
		true ->
			V39 = TemStrV39;
		_ ->
			case RefSize / Len4 > ?BinaryCopyRatio of
				true ->
					V39 = binary:copy(TemStrV39);
				_ ->
					V39 = TemStrV39
			end
	end,
	<<NumBits2:8, LeftBin14/binary>> = LeftBin13,
	case NumBits2 of
		33-> 
			<<V40:32/big-float, LeftBin15/binary>> = LeftBin14;
		65 ->
			<<V40:64/big-float, LeftBin15/binary>> = LeftBin14;
		_ ->
			<<V40:NumBits2/big-signed, LeftBin15/binary>> = LeftBin14
	end,
	<<NumBits3:8, LeftBin16/binary>> = LeftBin15,
	case NumBits3 of
		33-> 
			<<V41:32/big-float, LeftBin17/binary>> = LeftBin16;
		65 ->
			<<V41:64/big-float, LeftBin17/binary>> = LeftBin16;
		_ ->
			<<V41:NumBits3/big-signed, LeftBin17/binary>> = LeftBin16
	end,
	<<V42:32/big-float, V43:32/big-float, V44:32/big-float, V45:64/big-float, V46:64/big-float, V47:64/big-float, LeftBin18/binary>> = LeftBin17,
	<<Len5:16/big-unsigned, TemStrV48:Len5/binary, LeftBin19/binary>> = LeftBin18,
	case Len5 < ?BinaryShareSize of
		true ->
			V48 = TemStrV48;
		_ ->
			case RefSize / Len5 > ?BinaryCopyRatio of
				true ->
					V48 = binary:copy(TemStrV48);
				_ ->
					V48 = TemStrV48
			end
	end,
	<<Len6:16/big-unsigned, TemStrV49:Len6/binary, LeftBin20/binary>> = LeftBin19,
	case Len6 < ?BinaryShareSize of
		true ->
			V49 = TemStrV49;
		_ ->
			case RefSize / Len6 > ?BinaryCopyRatio of
				true ->
					V49 = binary:copy(TemStrV49);
				_ ->
					V49 = TemStrV49
			end
	end,
	<<Len7:16/big-unsigned, TemStrV50:Len7/binary, LeftBin21/binary>> = LeftBin20,
	case Len7 < ?BinaryShareSize of
		true ->
			V50 = TemStrV50;
		_ ->
			case RefSize / Len7 > ?BinaryCopyRatio of
				true ->
					V50 = binary:copy(TemStrV50);
				_ ->
					V50 = TemStrV50
			end
	end,
	<<V51:32/big-signed, LeftBin22/binary>> = LeftBin21,
	<<Len8:16/big-unsigned, TemStrV52:Len8/binary, LeftBin23/binary>> = LeftBin22,
	case Len8 < ?BinaryShareSize of
		true ->
			V52 = TemStrV52;
		_ ->
			case RefSize / Len8 > ?BinaryCopyRatio of
				true ->
					V52 = binary:copy(TemStrV52);
				_ ->
					V52 = TemStrV52
			end
	end,
	<<Len9:16/big-unsigned, TemStrV53:Len9/binary, LeftBin24/binary>> = LeftBin23,
	case Len9 < ?BinaryShareSize of
		true ->
			V53 = TemStrV53;
		_ ->
			case RefSize / Len9 > ?BinaryCopyRatio of
				true ->
					V53 = binary:copy(TemStrV53);
				_ ->
					V53 = TemStrV53
			end
	end,
	<<Len10:16/big-unsigned, TemStrV54:Len10/binary, LeftBin25/binary>> = LeftBin24,
	case Len10 < ?BinaryShareSize of
		true ->
			V54 = TemStrV54;
		_ ->
			case RefSize / Len10 > ?BinaryCopyRatio of
				true ->
					V54 = binary:copy(TemStrV54);
				_ ->
					V54 = TemStrV54
			end
	end,
	<<Len11:16/big-unsigned, TemStrV55:Len11/binary, LeftBin26/binary>> = LeftBin25,
	case Len11 < ?BinaryShareSize of
		true ->
			V55 = TemStrV55;
		_ ->
			case RefSize / Len11 > ?BinaryCopyRatio of
				true ->
					V55 = binary:copy(TemStrV55);
				_ ->
					V55 = TemStrV55
			end
	end,
	<<IsUndef1:8/big-unsigned, LeftBin27/binary>> = LeftBin26,
	case IsUndef1 of
		0 ->
			V56 = undefined,
			LeftBin28 = LeftBin27 ;
		_ ->
			{V56, LeftBin28} = decodeRec(5, LeftBin27)
	end,
	<<IsUndef2:8/big-unsigned, LeftBin29/binary>> = LeftBin28,
	case IsUndef2 of
		0 ->
			V57 = undefined,
			LeftBin30 = LeftBin29 ;
		_ ->
			{V57, LeftBin30} = decodeRec(5, LeftBin29)
	end,
	<<IsUndef3:8/big-unsigned, LeftBin31/binary>> = LeftBin30,
	case IsUndef3 of
		0 ->
			V58 = undefined,
			LeftBin32 = LeftBin31 ;
		_ ->
			{V58, LeftBin32} = decodeRec(5, LeftBin31)
	end,
	<<Len12:16/big-unsigned, LeftBin33/binary>> = LeftBin32,
	<<ListBin1:Len12/big-binary-unit:32, LeftBin34/binary>> = LeftBin33,
	V59 = [TemV || <<TemV:32/big-signed>> <= ListBin1],
	<<Len13:16/big-unsigned, LeftBin35/binary>> = LeftBin34,
	<<ListBin2:Len13/big-binary-unit:32, LeftBin36/binary>> = LeftBin35,
	V60 = [TemV || <<TemV:32/big-signed>> <= ListBin2],
	<<Len14:16/big-unsigned, LeftBin37/binary>> = LeftBin36,
	<<ListBin3:Len14/big-binary-unit:32, LeftBin38/binary>> = LeftBin37,
	V61 = [TemV || <<TemV:32/big-signed>> <= ListBin3],
	<<Len15:16/big-unsigned, LeftBin39/binary>> = LeftBin38,
	{V62, LeftBin40} = deStringList(Len15, LeftBin39, RefSize, []),
	<<V63:32/big-signed, LeftBin41/binary>> = LeftBin40,
	<<Len16:16/big-unsigned, LeftBin42/binary>> = LeftBin41,
	{V64, LeftBin43} = deStringList(Len16, LeftBin42, RefSize, []),
	<<Len17:16/big-unsigned, LeftBin44/binary>> = LeftBin43,
	{V65, LeftBin45} = deStringList(Len17, LeftBin44, RefSize, []),
	<<Len18:16/big-unsigned, LeftBin46/binary>> = LeftBin45,
	{V66, LeftBin47} = deStringList(Len18, LeftBin46, RefSize, []),
	<<Len19:16/big-unsigned, LeftBin48/binary>> = LeftBin47,
	{V67, LeftBin49} = deStringList(Len19, LeftBin48, RefSize, []),
	<<Len20:16/big-unsigned, LeftBin50/binary>> = LeftBin49,
	{V68, LeftBin51} = deStringList(Len20, LeftBin50, RefSize, []),
	<<Len21:16/big-unsigned, LeftBin52/binary>> = LeftBin51,
	<<ListBin10:Len21/big-binary-unit:8, LeftBin53/binary>> = LeftBin52,
	V69 = [TemV =:= 1 || <<TemV:8/big-unsigned>> <= ListBin10],
	<<Len22:16/big-unsigned, LeftBin54/binary>> = LeftBin53,
	<<ListBin11:Len22/big-binary-unit:8, LeftBin55/binary>> = LeftBin54,
	V70 = [TemV =:= 1 || <<TemV:8/big-unsigned>> <= ListBin11],
	<<Len23:16/big-unsigned, LeftBin56/binary>> = LeftBin55,
	<<ListBin12:Len23/big-binary-unit:8, LeftBin57/binary>> = LeftBin56,
	V71 = [TemV =:= 1 || <<TemV:8/big-unsigned>> <= ListBin12],
	<<Len24:16/big-unsigned, LeftBin58/binary>> = LeftBin57,
	{V72, LeftBin59} = deIntegerList(Len24, LeftBin58, []),
	<<Len25:16/big-unsigned, LeftBin60/binary>> = LeftBin59,
	{V73, LeftBin61} = deIntegerList(Len25, LeftBin60, []),
	<<Len26:16/big-unsigned, LeftBin62/binary>> = LeftBin61,
	{V74, LeftBin63} = deIntegerList(Len26, LeftBin62, []),
	<<Len27:16/big-unsigned, LeftBin64/binary>> = LeftBin63,
	{V75, LeftBin65} = deNumberList(Len27, LeftBin64, []),
	<<Len28:16/big-unsigned, LeftBin66/binary>> = LeftBin65,
	{V76, LeftBin67} = deNumberList(Len28, LeftBin66, []),
	<<Len29:16/big-unsigned, LeftBin68/binary>> = LeftBin67,
	{V77, LeftBin69} = deNumberList(Len29, LeftBin68, []),
	<<Len30:16/big-unsigned, LeftBin70/binary>> = LeftBin69,
	{V78, LeftBin71} = deRecordList(Len30, 2, LeftBin70, []),
	<<Len31:16/big-unsigned, LeftBin72/binary>> = LeftBin71,
	{V79, LeftBin73} = deRecordList(Len31, 2, LeftBin72, []),
	<<Len32:16/big-unsigned, TemStrV80:Len32/binary, LeftBin74/binary>> = LeftBin73,
	case Len32 < ?BinaryShareSize of
		true ->
			V80 = TemStrV80;
		_ ->
			case RefSize / Len32 > ?BinaryCopyRatio of
				true ->
					V80 = binary:copy(TemStrV80);
				_ ->
					V80 = TemStrV80
			end
	end,
	<<Len33:16/big-unsigned, LeftBin75/binary>> = LeftBin74,
	{V81, LeftBin76} = deRecordList(Len33, 2, LeftBin75, []),
	<<Len34:16/big-unsigned, LeftBin77/binary>> = LeftBin76,
	{V82, LeftBin78} = deRecordList(Len34, 41, LeftBin77, []),
	<<Len35:16/big-unsigned, LeftBin79/binary>> = LeftBin78,
	{V83, LeftBin80} = deRecordList(Len35, 41, LeftBin79, []),
	<<Len36:16/big-unsigned, LeftBin81/binary>> = LeftBin80,
	{V84, LeftBin82} = deRecordList(Len36, 41, LeftBin81, []),
	<<Len37:16/big-unsigned, LeftBin83/binary>> = LeftBin82,
	{V85, LeftBin84} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len38:16/big-unsigned, MK85:Len38/binary, MapBin1/binary>> = MapBin, <<MV85:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK85, MV85, MapAcc)) end)(Len37, LeftBin83, #{}),
	<<Len39:16/big-unsigned, LeftBin85/binary>> = LeftBin84,
	{V86, LeftBin86} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len40:16/big-unsigned, MK86:Len40/binary, MapBin1/binary>> = MapBin, <<MV86:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK86, MV86, MapAcc)) end)(Len39, LeftBin85, #{}),
	<<Len41:16/big-unsigned, LeftBin87/binary>> = LeftBin86,
	{V87, LeftBin88} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len42:16/big-unsigned, MK87:Len42/binary, MapBin1/binary>> = MapBin, <<MV87:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK87, MV87, MapAcc)) end)(Len41, LeftBin87, #{}),
	<<Len43:16/big-unsigned, LeftBin89/binary>> = LeftBin88,
	{V88, LeftBin90} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK88:32/big-signed, MapBin1/binary>> = MapBin, <<Len44:16/big-unsigned, MV88:Len44/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK88, MV88, MapAcc)) end)(Len43, LeftBin89, #{}),
	<<V89:32/big-signed, LeftBin91/binary>> = LeftBin90,
	<<Len45:16/big-unsigned, LeftBin92/binary>> = LeftBin91,
	{V90, LeftBin93} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK90:32/big-signed, MapBin1/binary>> = MapBin, <<Len46:16/big-unsigned, MV90:Len46/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK90, MV90, MapAcc)) end)(Len45, LeftBin92, #{}),
	<<Len47:16/big-unsigned, LeftBin94/binary>> = LeftBin93,
	{V91, LeftBin95} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK91:32/big-signed, MapBin1/binary>> = MapBin, <<Len48:16/big-unsigned, MV91:Len48/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK91, MV91, MapAcc)) end)(Len47, LeftBin94, #{}),
	<<Len49:16/big-unsigned, LeftBin96/binary>> = LeftBin95,
	{V92, LeftBin97} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len50:16/big-unsigned, MK92:Len50/binary, MapBin1/binary>> = MapBin, <<Len51:16/big-unsigned, MV92:Len51/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK92, MV92, MapAcc)) end)(Len49, LeftBin96, #{}),
	<<Len52:16/big-unsigned, LeftBin98/binary>> = LeftBin97,
	{V93, LeftBin99} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len53:16/big-unsigned, MK93:Len53/binary, MapBin1/binary>> = MapBin, <<Len54:16/big-unsigned, MV93:Len54/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK93, MV93, MapAcc)) end)(Len52, LeftBin98, #{}),
	<<Len55:16/big-unsigned, LeftBin100/binary>> = LeftBin99,
	{V94, LeftBin101} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len56:16/big-unsigned, MK94:Len56/binary, MapBin1/binary>> = MapBin, <<Len57:16/big-unsigned, MV94:Len57/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK94, MV94, MapAcc)) end)(Len55, LeftBin100, #{}),
	<<Len58:16/big-unsigned, LeftBin102/binary>> = LeftBin101,
	{V95, LeftBin103} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK95:32/big-signed, MapBin1/binary>> = MapBin, <<MV95:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK95, MV95, MapAcc)) end)(Len58, LeftBin102, #{}),
	<<Len59:16/big-unsigned, LeftBin104/binary>> = LeftBin103,
	{V96, LeftBin105} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK96:32/big-signed, MapBin1/binary>> = MapBin, <<MV96:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK96, MV96, MapAcc)) end)(Len59, LeftBin104, #{}),
	<<Len60:16/big-unsigned, LeftBin106/binary>> = LeftBin105,
	{V97, LeftBin107} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK97:32/big-signed, MapBin1/binary>> = MapBin, <<MV97:32/big-signed, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK97, MV97, MapAcc)) end)(Len60, LeftBin106, #{}),
	<<Len61:16/big-unsigned, LeftBin108/binary>> = LeftBin107,
	{V98, LeftBin109} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len62:16/big-unsigned, MK98:Len62/binary, MapBin1/binary>> = MapBin, <<Len63:16/big-unsigned, MV98:Len63/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK98, MV98, MapAcc)) end)(Len61, LeftBin108, #{}),
	<<Len64:16/big-unsigned, LeftBin110/binary>> = LeftBin109,
	{V99, LeftBin111} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len65:16/big-unsigned, MK99:Len65/binary, MapBin1/binary>> = MapBin, <<Len66:16/big-unsigned, MV99:Len66/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK99, MV99, MapAcc)) end)(Len64, LeftBin110, #{}),
	<<Len67:16/big-unsigned, LeftBin112/binary>> = LeftBin111,
	{V100, LeftBin113} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len68:16/big-unsigned, MK100:Len68/binary, MapBin1/binary>> = MapBin, <<Len69:16/big-unsigned, MV100:Len69/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK100, MV100, MapAcc)) end)(Len67, LeftBin112, #{}),
	<<Len70:16/big-unsigned, LeftBin114/binary>> = LeftBin113,
	{V101, LeftBin115} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK101:32/big-signed, MapBin1/binary>> = MapBin, <<Len71:16/big-unsigned, MV101:Len71/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK101, MV101, MapAcc)) end)(Len70, LeftBin114, #{}),
	<<Len72:16/big-unsigned, LeftBin116/binary>> = LeftBin115,
	{V102, LeftBin117} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK102:32/big-signed, MapBin1/binary>> = MapBin, <<Len73:16/big-unsigned, MV102:Len73/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK102, MV102, MapAcc)) end)(Len72, LeftBin116, #{}),
	<<Len74:16/big-unsigned, LeftBin118/binary>> = LeftBin117,
	{V103, LeftBin119} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK103:32/big-signed, MapBin1/binary>> = MapBin, <<Len75:16/big-unsigned, MV103:Len75/binary, MapBin2/binary>> = MapBin1, DeMap(N - 1, MapBin2, maps:put(MK103, MV103, MapAcc)) end)(Len74, LeftBin118, #{}),
	<<Len76:16/big-unsigned, LeftBin120/binary>> = LeftBin119,
	{V104, LeftBin121} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len77:16/big-unsigned, MK104:Len77/binary, MapBin1/binary>> = MapBin, {MV104, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK104, MV104, MapAcc)) end)(Len76, LeftBin120, #{}),
	<<Len78:16/big-unsigned, LeftBin122/binary>> = LeftBin121,
	{V105, LeftBin123} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len79:16/big-unsigned, MK105:Len79/binary, MapBin1/binary>> = MapBin, {MV105, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK105, MV105, MapAcc)) end)(Len78, LeftBin122, #{}),
	<<Len80:16/big-unsigned, LeftBin124/binary>> = LeftBin123,
	{V106, LeftBin125} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<Len81:16/big-unsigned, MK106:Len81/binary, MapBin1/binary>> = MapBin, {MV106, MapBin2} = decodeRec(2, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK106, MV106, MapAcc)) end)(Len80, LeftBin124, #{}),
	<<Len82:16/big-unsigned, LeftBin126/binary>> = LeftBin125,
	{V107, LeftBin127} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK107:32/big-signed, MapBin1/binary>> = MapBin, {MV107, MapBin2} = decodeRec(41, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK107, MV107, MapAcc)) end)(Len82, LeftBin126, #{}),
	<<Len83:16/big-unsigned, LeftBin128/binary>> = LeftBin127,
	{V108, LeftBin129} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK108:32/big-signed, MapBin1/binary>> = MapBin, {MV108, MapBin2} = decodeRec(41, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK108, MV108, MapAcc)) end)(Len83, LeftBin128, #{}),
	<<Len84:16/big-unsigned, LeftBin130/binary>> = LeftBin129,
	{V109, LeftBin131} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> <<MK109:32/big-signed, MapBin1/binary>> = MapBin, {MV109, MapBin2} = decodeRec(41, MapBin1), DeMap(N - 1, MapBin2, maps:put(MK109, MV109, MapAcc)) end)(Len84, LeftBin130, #{}),
	<<OneofTag4:8/big-unsigned, LeftBin132/binary>> = LeftBin131,
	case OneofTag4 of
		0 ->
			V110 = undefined,
			LeftBin133 = LeftBin132;
		1 ->
			<<TemV110:32/big-signed, LeftBin133/binary>> = LeftBin132,
			V110 = {gold, TemV110};
		2 ->
			<<Len85:16/big-unsigned, TemV110:Len85/binary, LeftBin133/binary>> = LeftBin132,
			V110 = {coupon, TemV110};
		3 ->
			<<Len86:16/big-unsigned, TemV110:Len86/binary, LeftBin133/binary>> = LeftBin132,
			V110 = {voucher, TemV110};
		_ ->
			V110 = undefined,
			LeftBin133 = LeftBin132,
			throw({invalid_oneof_tag, OneofTag4})
	end,
	<<V111:32/big-signed, LeftBin134/binary>> = LeftBin133,
	<<OneofTag5:8/big-unsigned, LeftBin135/binary>> = LeftBin134,
	case OneofTag5 of
		0 ->
			V112 = undefined,
			LeftBin136 = LeftBin135;
		1 ->
			<<TemV112:32/big-signed, LeftBin136/binary>> = LeftBin135,
			V112 = {gold, TemV112};
		2 ->
			<<Len87:16/big-unsigned, TemV112:Len87/binary, LeftBin136/binary>> = LeftBin135,
			V112 = {coupon, TemV112};
		3 ->
			{TemV112, LeftBin136} = decodeRec(2, LeftBin135),
			V112 = {phone, TemV112};
		_ ->
			V112 = undefined,
			LeftBin136 = LeftBin135,
			throw({invalid_oneof_tag, OneofTag5})
	end,
	<<Len88:16/big-unsigned, TemStrV113:Len88/binary, LeftBin137/binary>> = LeftBin136,
	case Len88 < ?BinaryShareSize of
		true ->
			V113 = TemStrV113;
		_ ->
			case RefSize / Len88 > ?BinaryCopyRatio of
				true ->
					V113 = binary:copy(TemStrV113);
				_ ->
					V113 = TemStrV113
			end
	end,
	<<OneofTag6:8/big-unsigned, LeftBin138/binary>> = LeftBin137,
	case OneofTag6 of
		0 ->
			V114 = undefined,
			LeftBin139 = LeftBin138;
		1 ->
			<<TemV114:32/big-signed, LeftBin139/binary>> = LeftBin138,
			V114 = {gold, TemV114};
		2 ->
			{TemV114, LeftBin139} = decodeRec(41, LeftBin138),
			V114 = {leaf, TemV114};
		3 ->
			<<Len89:16/big-unsigned, ListBin25/binary>> = LeftBin138, {TemV114, LeftBin139} = (fun DeL(0, __LB, __Acc) -> {lists:reverse(__Acc), __LB}; DeL(__N, LB0TemV114, __Acc) -> <<LETemV114:32/big-signed, LB1TemV114/binary>> = LB0TemV114, DeL(__N - 1, LB1TemV114, [LETemV114 | __Acc]) end)(Len89, ListBin25, []),
			V114 = {ids, TemV114};
		_ ->
			V114 = undefined,
			LeftBin139 = LeftBin138,
			throw({invalid_oneof_tag, OneofTag6})
	end,
	<<IsUndef4:8/big-unsigned, LeftBin140/binary>> = LeftBin139,
	case IsUndef4 of
		0 ->
			V115 = undefined,
			LeftBin141 = LeftBin140 ;
		_ ->
			{V115, LeftBin141} = decodeRec(2, LeftBin140)
	end,
	<<IsUndef5:8/big-unsigned, LeftBin142/binary>> = LeftBin141,
	case IsUndef5 of
		0 ->
			V116 = undefined,
			LeftBin143 = LeftBin142 ;
		_ ->
			{V116, LeftBin143} = decodeRec(2, LeftBin142)
	end,
	<<Len90:16/big-unsigned, TemStrV117:Len90/binary, LeftBin144/binary>> = LeftBin143,
	case Len90 < ?BinaryShareSize of
		true ->
			V117 = TemStrV117;
		_ ->
			case RefSize / Len90 > ?BinaryCopyRatio of
				true ->
					V117 = binary:copy(TemStrV117);
				_ ->
					V117 = TemStrV117
			end
	end,
	<<IsUndef6:8/big-unsigned, LeftBin145/binary>> = LeftBin144,
	case IsUndef6 of
		0 ->
			V118 = undefined,
			LeftBin146 = LeftBin145 ;
		_ ->
			{V118, LeftBin146} = decodeRec(2, LeftBin145)
	end,
	<<IsUndef7:8/big-unsigned, LeftBin147/binary>> = LeftBin146,
	case IsUndef7 of
		0 ->
			V119 = undefined,
			LeftBin148 = LeftBin147 ;
		_ ->
			{V119, LeftBin148} = decodeRec(41, LeftBin147)
	end,
	<<IsUndef8:8/big-unsigned, LeftBin149/binary>> = LeftBin148,
	case IsUndef8 of
		0 ->
			V120 = undefined,
			LeftBin150 = LeftBin149 ;
		_ ->
			{V120, LeftBin150} = decodeRec(41, LeftBin149)
	end,
	<<IsUndef9:8/big-unsigned, LeftBin151/binary>> = LeftBin150,
	case IsUndef9 of
		0 ->
			V121 = undefined,
			LeftBin152 = LeftBin151 ;
		_ ->
			{V121, LeftBin152} = decodeRec(41, LeftBin151)
	end,
	<<IsUndef10:8/big-unsigned, LeftBin153/binary>> = LeftBin152,
	case IsUndef10 of
		0 ->
			V122 = undefined,
			LeftBin154 = LeftBin153 ;
		_ ->
			{V122, LeftBin154} = decodeRec(42, LeftBin153)
	end,
	<<IsUndef11:8/big-unsigned, LeftBin155/binary>> = LeftBin154,
	case IsUndef11 of
		0 ->
			V123 = undefined,
			LeftBin156 = LeftBin155 ;
		_ ->
			{V123, LeftBin156} = decodeRec(42, LeftBin155)
	end,
	<<IsUndef12:8/big-unsigned, LeftBin157/binary>> = LeftBin156,
	case IsUndef12 of
		0 ->
			V124 = undefined,
			LeftBin158 = LeftBin157 ;
		_ ->
			{V124, LeftBin158} = decodeRec(42, LeftBin157)
	end,
	<<IsUndef13:8/big-unsigned, LeftBin159/binary>> = LeftBin158,
	case IsUndef13 of
		0 ->
			V125 = undefined,
			LeftBin160 = LeftBin159 ;
		_ ->
			{V125, LeftBin160} = decodeRec(43, LeftBin159)
	end,
	<<IsUndef14:8/big-unsigned, LeftBin161/binary>> = LeftBin160,
	case IsUndef14 of
		0 ->
			V126 = undefined,
			LeftBin162 = LeftBin161 ;
		_ ->
			{V126, LeftBin162} = decodeRec(43, LeftBin161)
	end,
	<<IsUndef15:8/big-unsigned, LeftBin163/binary>> = LeftBin162,
	case IsUndef15 of
		0 ->
			V127 = undefined,
			LeftBin164 = LeftBin163 ;
		_ ->
			{V127, LeftBin164} = decodeRec(43, LeftBin163)
	end,
	{comboHer, {tRepeatAll, V1, V2, V3, V4, V5, V6, V7, V8, V9, V10, V11, V12, V13, V14, V15, V16, V17, V18, V19, V20, V21, V22, V23, V24, V25, V26, V27, V28, V29, V30, V31, V32, V33, V34, V35, V36, V37, V38, V39, V40, V41, V42, V43, V44, V45, V46, V47, V48, V49, V50, V51, V52, V53, V54, V55, V56, V57, V58, V59, V60, V61, V62, V63, V64, V65, V66, V67, V68, V69, V70, V71, V72, V73, V74, V75, V76, V77, V78, V79, V80, V81, V82, V83, V84, V85, V86, V87, V88, V89, V90, V91, V92, V93, V94, V95, V96, V97, V98, V99, V100, V101, V102, V103, V104, V105, V106, V107, V108, V109, V110, V111, V112, V113, V114, V115, V116, V117, V118, V119, V120, V121, V122, V123, V124, V125, V126, V127}};
decodeBin(_, _) ->
	{undefinedHer, {}}.

