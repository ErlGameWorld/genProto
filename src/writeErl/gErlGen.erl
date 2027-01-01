-module(gErlGen).
-include("genDef.hrl").

-export([
   genErl/4
]).

%% 每个 .erl 头部内联的编解码宏 + 常量。
%% 以前这些放在单独的公共头文件里，现在直接铺进每个模块产物，少一个公共头文件。
macroSection() ->
<<"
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

">>.

%% 类型定义只出现一次，放 protoMsg.hrl 顶部：各模块 hrl 里的 record 字段要用
%% int32() / uint64() 这些类型，而 hrl 是被 protoMsg.hrl include 进来的，
%% 所以类型必须排在 include 之前。
typeSection() ->
<<"-ifndef(__pbTypes__).
-define(__pbTypes__, true).

-type int8() :: -128..127.
-type int16() :: -32768..32767.
-type int32() :: -2147483648..2147483647.
-type int64() :: -9223372036854775808..9223372036854775807.
-type uint8() :: 0..255.
-type uint16() :: 0..65535.
-type uint32() :: 0..4294967295.
-type uint64() :: 0..18446744073709551615.
-type double() :: float().

-endif.

">>.

%% 单模块头文件 pbXxx.hrl：本模块 record + 它引用到的其他模块头。
%% 依赖写进本文件是为了「单独 include 也能编译」——否则 IDE 打开单个 .hrl 时
%% 看不到 #comboLeaf{} 这类外模块 record，会满屏红。
%% 被 protoMsg.hrl 重复 include 时靠 -ifndef guard 挡住，不会重复定义。
moduleHrlHeader(ModName, DepMods0) ->
   DepMods = lists:usort([D || D <- DepMods0, D =/= ModName]),
   Incs = << <<"-include(\"", D/binary, ".hrl\").\n">> || D <- DepMods >>,
   <<(genProto:buildStamp(<<"%%">>))/binary, "-ifndef(__", ModName/binary, "_h__).
-define(__", ModName/binary, "_h__, true).

",
     Incs/binary,
     "\n">>.

moduleHrlFooter() ->
<<"
-endif.
">>.

%% 入口模块 protoMsg.erl 的头：对外 API 不变，实现转发到各 pbXxx 模块。
protoErlHeader() ->
<<(genProto:buildStamp(<<"%%">>))/binary, "-module(protoMsg).

-include(\"protoMsg.hrl\").
",
  (macroSection())/binary,
  "
-compile([nowarn_unused_vars, nowarn_unused_function]).

-export([encodeIol/1, encodeBin/1,  encodeIol/2, subEncode/1, subEncode/2, decode/1,  decodeBin/2, decodeRec/2, getMsgName/1]).

">>.

%% 编解码标量/列表 helper：每个模块产物里都复制一份，保证热路径是本地调用。
helperFuncs() ->
<<"listLen(List) ->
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
">>.

%% 入口模块的对外 API：签名与拆分前完全一致，实现转发到各 pbXxx 模块。
entryApiFuncs() ->
<<"decode(Bin) ->
   <<MsgId:16/big, MsgBin/binary>> = Bin,
   decodeBin(MsgId, MsgBin).

encodeIol(RecMsg) ->
   encodeIol(erlang:element(1, RecMsg), RecMsg).

encodeBin(RecMsg) ->
   erlang:iolist_to_binary(encodeIol(RecMsg)).

subEncode(RecMsg) ->
   subEncode(erlang:element(1, RecMsg), RecMsg).\n\n">>.

%% protoMsg.hrl 里字段右侧注释的起始列（按字符算，1 基）。
%% 左侧不足 60 列就补空格，让注释正好从第 60 个字符开始；超过 60 列则空一格再写注释。
-define(HrlCommentCol, 60).

%% @doc 生成 record 内部的字段行（一行一个字段，行尾带换行）。
genMsgHrl([], _Index, _FieldCmts, HrlBinStr, _AliasSet) ->
   HrlBinStr;
genMsgHrl([FieldInfo | FieldList], Index, FieldCmts, HrlBinStr, AliasSet) ->
   Prefix =
      case Index of
         1 ->
            <<"\t">>;
         _ ->
            <<"\t, ">>
      end,
   BodyStr = stripTailNewline(gErlField:builtRecStr(FieldInfo, AliasSet)),
   LineStr = <<Prefix/binary, BodyStr/binary>>,
   CmtStr = alignComment(LineStr, fieldComment(FieldInfo, FieldCmts)),
   genMsgHrl(FieldList, Index + 1, FieldCmts, <<HrlBinStr/binary, LineStr/binary, CmtStr/binary, "\n">>, AliasSet).

%% @doc 取字段注释：普通字段按字段名查，oneof 按 oneof 名查。
fieldComment({oneof, Name, _Branches}, FieldCmts) ->
   lookupComment(Name, FieldCmts);
fieldComment({_TypeStr, Name}, FieldCmts) ->
   lookupComment(Name, FieldCmts).

lookupComment(Name, FieldCmts) when is_map(FieldCmts) ->
   case maps:find(Name, FieldCmts) of
      {ok, Cmt} ->
         Cmt;
      _ ->
         <<>>
   end;
lookupComment(_Name, _FieldCmts) ->
   <<>>.

%% @doc 把注释右对齐：`%%` 从第 ?HrlCommentCol 列开始；
%% 左边已经占到第 60 列或更长时，只空一格再写注释。
alignComment(_LineStr, <<>>) ->
   <<>>;
alignComment(LineStr, CmtStr) ->
   Width = textWidth(LineStr),
   PadLen =
      case Width < ?HrlCommentCol - 1 of
         true ->
            ?HrlCommentCol - Width - 1;
         _ ->
            1
      end,
   <<(binary:copy(<<" ">>, PadLen))/binary, "%% ", CmtStr/binary>>.

%% @doc 按字符数算宽度（tab 记 1 列）。
textWidth(BinStr) ->
   try
      length(unicode:characters_to_list(BinStr))
   catch
      _:_ ->
         byte_size(BinStr)
   end.

%% @doc 去掉 builtRecStr 末尾的换行，行分隔统一由 genMsgHrl 处理。
stripTailNewline(<<>>) ->
   <<>>;
stripTailNewline(BinStr) ->
   Size = byte_size(BinStr),
   case binary:last(BinStr) of
      $\n ->
         binary:part(BinStr, 0, Size - 1);
      _ ->
         BinStr
   end.

%% @doc 协议注释：每行前加 `%% `，末尾补换行；没有注释时返回空。
formatMsgComment(<<>>) ->
   <<>>;
formatMsgComment(MsgComment) when is_binary(MsgComment) ->
   Lines = binary:split(MsgComment, <<"\n">>, [global]),
   <<<<"%% ", Line/binary, "\n">> || Line <- Lines, Line =/= <<>>>>;
formatMsgComment(_MsgComment) ->
   <<>>.

spellHead([], _Index, HeadBinStr) ->
   HeadBinStr;
spellHead([_FieldInfo | FieldList], Index, HeadBinStr) ->
   spellHead(FieldList, Index + 1, <<HeadBinStr/binary, ", V", (integer_to_binary(Index))/binary>>).

spellBody([], _Index, BodyBinStr) ->
   BodyBinStr;
spellBody([FieldInfo], Index, BodyBinStr) ->
   TemV = <<"V", (integer_to_binary(Index))/binary>>,
   <<BodyBinStr/binary, (gErlField:builtPackExpr(FieldInfo, TemV))/binary>>;
spellBody([FieldInfo | FieldList], Index, BodyBinStr) ->
   TemV = <<"V", (integer_to_binary(Index))/binary>>,
   NewBodyBinStr = <<BodyBinStr/binary, (gErlField:builtPackExpr(FieldInfo, TemV))/binary, ", ">>,
   spellBody(FieldList, Index + 1, NewBodyBinStr).

spellErrCodeHrl([], ErrBinStr) ->
   ErrBinStr;
spellErrCodeHrl([{ErrName, ErrCodeId, ComDesc} | SortedErrList], ErrBinStr) ->
   ErrStr = <<"-define(", ErrName/binary, ", ", (integer_to_binary(ErrCodeId))/binary, ").\t\t%% ", ComDesc/binary, "\n">>,
   spellErrCodeHrl(SortedErrList, <<ErrBinStr/binary, ErrStr/binary>>).

genEncodeRec({MsgName, MsgId, FieldList, _MsgComment, _FieldCmts}, IsForBin) ->
   FieldLen = length(FieldList),
   TemStr = spellHead(FieldList, 1, <<"">>),
   HeadStr =
      case IsForBin of
         true ->
            <<"encodeIol(", MsgName/binary, ", {_", TemStr/binary, "}) ->\n\t">>;
         _ ->
            <<"subEncode(", MsgName/binary, ", {_", TemStr/binary, "}) ->\n\t">>
      end,

   BodyStr = spellBody(FieldList, 1, <<"">>),
   case IsForBin of
      true ->
         case FieldLen > 0 of
            true ->
               <<HeadStr/binary, "[<<", (integer_to_binary(MsgId))/binary, ":16/big-unsigned>>, ", BodyStr/binary, "];\n">>;
            _ ->
               <<HeadStr/binary, "[<<", (integer_to_binary(MsgId))/binary, ":16/big-unsigned>>];\n">>
         end;
      _ ->
         case FieldLen > 0 of
            true ->
               <<HeadStr/binary, "[", BodyStr/binary, "];\n">>;
            _ ->
               <<HeadStr/binary, "[];\n">>
         end
   end.

resetPd() ->
   erlang:put(pd_v, 0),
   erlang:put(pd_len, 0),
   erlang:put(pd_bool, 0),
   erlang:put(pd_leftBin, 0),
   erlang:put(pd_intBits, 0),
   erlang:put(pd_numBits, 0),
   erlang:put(pd_listBin, 0),
   erlang:put(pd_isUndef, 0),
   erlang:put(pd_isCalcRefSize, 0).

getIndexStr(Type) ->
   Index = erlang:get(Type),
   integer_to_binary(Index).

useIndexStr(Type) ->
   Index = erlang:get(Type) + 1,
   erlang:put(Type, Index),
   integer_to_binary(Index).

isCalcRefSize() ->
   erlang:get(pd_isCalcRefSize) > 0.

initSubRec() ->
   erlang:put(pd_subRec, []).

getSubRec() ->
   erlang:get(pd_subRec).

initSubSubRec() ->
   erlang:put(pd_subSubRec, []).

getSubSubRec() ->
   erlang:get(pd_subSubRec).

addSubRec({MsgName, _MsgId, _FieldList, _MsgComment, _FieldCmts} = Info, IsForBin) when IsForBin ->
   OldList = erlang:get(pd_subRec),
   case lists:keyfind(MsgName, 1, OldList) of
      false ->
         erlang:put(pd_subRec, [Info | OldList]);
      _ ->
         ignore
   end;
addSubRec({MsgName, _MsgId, _FieldList, _MsgComment, _FieldCmts} = Info, _IsForBin) ->
   OldAllList = erlang:get(pd_subRec),
   case lists:keyfind(MsgName, 1, OldAllList) of
      false ->
         erlang:put(pd_subRec, [Info | OldAllList]),
         OldSubList = erlang:get(pd_subSubRec),
         case lists:keyfind(MsgName, 1, OldSubList) of
            false ->
               erlang:put(pd_subSubRec, [Info | OldSubList]);
            _ ->
               ignore
         end;
      _ ->
         ignore
   end.

genDecodeBin({MsgName, MsgId, FieldList, _MsgComment, _FieldCmts}, SortedSProtoList, IsForBin) ->
   FieldLen = length(FieldList),
   case IsForBin of
      true ->
         HeadStr = <<"decodeBin(", (integer_to_binary(MsgId))/binary, ", LeftBin", (getIndexStr(pd_leftBin))/binary, ") ->\n">>;
      _ ->
         HeadStr = <<"decodeRec(", (integer_to_binary(MsgId))/binary, ", LeftBin", (getIndexStr(pd_leftBin))/binary, ") ->\n">>
   end,

   FunBody =
      fun(FieldInfo, {IsSimple, StrAcc}) ->
         case FieldInfo of
            {oneof, _OneofName, Branches} ->
               decodeOneofField(Branches, IsSimple, StrAcc, SortedSProtoList, IsForBin);
            {FieldType, _FieldName} ->
         case FieldType of
            <<"bool">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseBoolStr = useIndexStr(pd_bool),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               BoolStr = <<"\t<<Bool", UseBoolStr/binary, ":8/big-unsigned, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               UseVStr = useIndexStr(pd_v),
               VStr = <<"\tV", UseVStr/binary, " = Bool", UseBoolStr/binary, " =:= 1,\n">>,
               {false, <<StrAcc/binary, TemStr/binary, BoolStr/binary, VStr/binary>>};
            <<"int8">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":8/big-signed, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":8/big-signed, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"uint8">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":8/big-unsigned, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":8/big-unsigned, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"int16">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":16/big-signed, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":16/big-signed, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"uint16">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":16/big-unsigned, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":16/big-unsigned, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"int32">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":32/big-signed, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":32/big-signed, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"uint32">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":32/big-unsigned, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":32/big-unsigned, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"int64">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":64/big-signed, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":64/big-signed, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"uint64">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":64/big-unsigned, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":64/big-unsigned, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"float">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":32/big-float, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":32/big-float, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"double">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        <<"V", UseVStr/binary, ":64/big-float, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        <<"\t<<V", UseVStr/binary, ":64/big-float, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"string">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseLenStr = useIndexStr(pd_len),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               UseVStr = useIndexStr(pd_v),
               RefSizeStr =
                  case isCalcRefSize() of
                     false ->
                        useIndexStr(pd_isCalcRefSize),
                        <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>;
                     _ ->
                        <<"">>
                  end,
               StrStr = <<"\t<<Len", UseLenStr/binary, ":16/big-unsigned, TemStrV", UseVStr/binary, ":Len", UseLenStr/binary, "/binary, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               VStr = <<"\tcase Len", UseLenStr/binary, " < ?BinaryShareSize of\n\t\t",
                  "true ->\n\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, ";\n\t\t",
                  "_ ->\n\t\t\tcase RefSize / Len", UseLenStr/binary, " > ?BinaryCopyRatio of\n\t\t\t\t",
                  "true ->\n\t\t\t\t\tV", UseVStr/binary, " = binary:copy(TemStrV", UseVStr/binary, ");\n\t\t\t\t",
                  "_ ->\n\t\t\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, "\n\t\t\tend\n\tend,\n">>,
               {false, <<StrAcc/binary, TemStr/binary, RefSizeStr/binary, StrStr/binary, VStr/binary>>};
            <<"binary">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseLenStr = useIndexStr(pd_len),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               UseVStr = useIndexStr(pd_v),
               RefSizeStr =
                  case isCalcRefSize() of
                     false ->
                        useIndexStr(pd_isCalcRefSize),
                        <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>;
                     _ ->
                        <<"">>
                  end,
               StrStr = <<"\t<<Len", UseLenStr/binary, ":16/big-unsigned, TemStrV", UseVStr/binary, ":Len", UseLenStr/binary, "/binary, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               VStr = <<"\tcase Len", UseLenStr/binary, " < ?BinaryShareSize of\n\t\t",
                  "true ->\n\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, ";\n\t\t",
                  "_ ->\n\t\t\tcase RefSize / Len", UseLenStr/binary, " > ?BinaryCopyRatio of\n\t\t\t\t",
                  "true ->\n\t\t\t\t\tV", UseVStr/binary, " = binary:copy(TemStrV", UseVStr/binary, ");\n\t\t\t\t",
                  "_ ->\n\t\t\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, "\n\t\t\tend\n\tend,\n">>,
               {false, <<StrAcc/binary, TemStr/binary, RefSizeStr/binary, StrStr/binary, VStr/binary>>};
            <<"bytes">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseLenStr = useIndexStr(pd_len),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               UseVStr = useIndexStr(pd_v),
               RefSizeStr =
                  case isCalcRefSize() of
                     false ->
                        useIndexStr(pd_isCalcRefSize),
                        <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>;
                     _ ->
                        <<"">>
                  end,
               StrStr = <<"\t<<Len", UseLenStr/binary, ":32/big-unsigned, TemStrV", UseVStr/binary, ":Len", UseLenStr/binary, "/binary, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               VStr = <<"\tcase Len", UseLenStr/binary, " < ?BinaryShareSize of\n\t\t",
                  "true ->\n\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, ";\n\t\t",
                  "_ ->\n\t\t\tcase RefSize / Len", UseLenStr/binary, " > ?BinaryCopyRatio of\n\t\t\t\t",
                  "true ->\n\t\t\t\t\tV", UseVStr/binary, " = binary:copy(TemStrV", UseVStr/binary, ");\n\t\t\t\t",
                  "_ ->\n\t\t\t\t\tV", UseVStr/binary, " = TemStrV", UseVStr/binary, "\n\t\t\tend\n\tend,\n">>,
               {false, <<StrAcc/binary, TemStr/binary, RefSizeStr/binary, StrStr/binary, VStr/binary>>};
            <<"integer">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        UseVStr = useIndexStr(pd_v),
                        UseIntBitsStr = useIndexStr(pd_intBits),
                        <<"IntBits", UseIntBitsStr/binary, ":8, V", UseVStr/binary, ":IntBits", UseIntBitsStr/binary, "/big-signed, ">>;
                     _ ->
                        UseVStr = useIndexStr(pd_v),
                        UseIntBitsStr = useIndexStr(pd_intBits),
                        <<"\t<<IntBits", UseIntBitsStr/binary, ":8, V", UseVStr/binary, ":IntBits", UseIntBitsStr/binary, "/big-signed, ">>
                  end,
               {true, <<StrAcc/binary, TemStr/binary>>};
            <<"number">> ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseNumBitsStr = useIndexStr(pd_numBits),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               NumStr = <<"\t<<NumBits", UseNumBitsStr/binary, ":8, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               UseVStr = useIndexStr(pd_v),
               UseLeftBinStr3 = useIndexStr(pd_leftBin),
               VStr =
                  <<"\tcase NumBits", UseNumBitsStr/binary, " of\n\t\t33-> \n\t\t\t<<V", UseVStr/binary, ":32/big-float, LeftBin", UseLeftBinStr3/binary,
                  "/binary>> = LeftBin", UseLeftBinStr2/binary, ";\n\t\t65 ->\n\t\t\t<<V", UseVStr/binary, ":64/big-float, LeftBin", UseLeftBinStr3/binary,
                  "/binary>> = LeftBin", UseLeftBinStr2/binary, ";\n\t\t_ ->\n\t\t\t<<V", UseVStr/binary, ":NumBits", UseNumBitsStr/binary, "/big-signed, LeftBin", UseLeftBinStr3/binary,
                  "/binary>> = LeftBin", UseLeftBinStr2/binary, "\n\tend,\n">>,
               {false, <<StrAcc/binary, TemStr/binary, NumStr/binary, VStr/binary>>};
            <<"list[", LeftStr/binary>> ->
               [SubTypeStr | _] = re:split(LeftStr, <<"\\]">>, [{return, binary}]),
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,

               UseLenStr = useIndexStr(pd_len),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               UseVStr = useIndexStr(pd_v),
               UseListBinStr = useIndexStr(pd_listBin),
               GetLeftBinStr3 = getIndexStr(pd_leftBin),
               UseLeftBinStr3 = useIndexStr(pd_leftBin),
               LenStr = <<"\t<<Len", UseLenStr/binary, ":16/big-unsigned, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               DeListStr =
                  case SubTypeStr of
                     <<"bool">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:8, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV =:= 1 || <<TemV:8/big-unsigned>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"int8">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:8, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:8/big-signed>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"uint8">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:8, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:8/big-unsigned>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"int16">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:16, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:16/big-signed>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"uint16">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:16, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:16/big-unsigned>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"int32">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:32, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:32/big-signed>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"uint32">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:32, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:32/big-unsigned>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"int64">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:64, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:64/big-signed>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"uint64">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:64, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:64/big-unsigned>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"integer">> ->
                        <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deIntegerList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", []),\n">>;
                     <<"number">> ->
                        <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deNumberList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", []),\n">>;
                     <<"float">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:32, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:32/big-float>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"double">> ->
                        ListBinStr = <<"\t<<ListBin", UseListBinStr/binary, ":Len", UseLenStr/binary, "/big-binary-unit:64, LeftBin", UseLeftBinStr3/binary, "/binary>> = LeftBin", GetLeftBinStr3/binary, ",\n">>,
                        VStr = <<"\tV", UseVStr/binary, " = [TemV || <<TemV:64/big-float>> <= ListBin", UseListBinStr/binary, "],\n">>,
                        <<ListBinStr/binary, VStr/binary>>;
                     <<"string">> ->
                        case isCalcRefSize() of
                           true ->
                              <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deStringList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>;
                           _ ->
                              useIndexStr(pd_isCalcRefSize),
                              RefSizeStr = <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>,
                              VStr = <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deStringList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>,
                              <<RefSizeStr/binary, VStr/binary>>
                        end;
                     <<"binary">> ->
                        case isCalcRefSize() of
                           true ->
                              <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deStringList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>;
                           _ ->
                              useIndexStr(pd_isCalcRefSize),
                              RefSizeStr = <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>,
                              VStr = <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deStringList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>,
                              <<RefSizeStr/binary, VStr/binary>>
                        end;
                     <<"bytes">> ->
                        case isCalcRefSize() of
                           true ->
                              <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deBytesList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>;
                           _ ->
                              useIndexStr(pd_isCalcRefSize),
                              RefSizeStr = <<"\tRefSize = binary:referenced_byte_size(LeftBin0),\n">>,
                              VStr = <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deBytesList(Len", UseLenStr/binary, ", LeftBin", GetLeftBinStr3/binary, ", RefSize, []),\n">>,
                              <<RefSizeStr/binary, VStr/binary>>
                        end;
                     ListRecord ->
                        case lists:keyfind(ListRecord, 1, SortedSProtoList) of
                           {ListRecord, ListMsgId, _, _, _} = RecordInfo ->
                              addSubRec(RecordInfo, IsForBin),
                              <<"\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = deRecordList(Len", UseLenStr/binary, ", ", (integer_to_binary(ListMsgId))/binary, ", LeftBin", GetLeftBinStr3/binary, ", []),\n">>;
                           _ ->
                              io:format("this an Record undefined :~p~n", [ListRecord]),
                              throw(record_undefined)
                        end
                  end,
               {false, <<StrAcc/binary, TemStr/binary, LenStr/binary, DeListStr/binary>>};
            <<"map<", _/binary>> = MapType ->
               decodeMapField(MapType, IsSimple, StrAcc, SortedSProtoList, IsForBin);
            OtherRecord ->
               TemStr =
                  case IsSimple of
                     true ->
                        GetLeftBinStr1 = getIndexStr(pd_leftBin),
                        UseLeftBinStr1 = useIndexStr(pd_leftBin),
                        <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
                     _ ->
                        <<"">>
                  end,
               UseIsUndefStr = useIndexStr(pd_isUndef),
               GetLeftBinStr2 = getIndexStr(pd_leftBin),
               UseLeftBinStr2 = useIndexStr(pd_leftBin),
               IsStr = <<"\t<<IsUndef", UseIsUndefStr/binary, ":8/big-unsigned, LeftBin", UseLeftBinStr2/binary, "/binary>> = LeftBin", GetLeftBinStr2/binary, ",\n">>,
               UseVStr = useIndexStr(pd_v),
               UseLeftBinStr3 = useIndexStr(pd_leftBin),
               case lists:keyfind(OtherRecord, 1, SortedSProtoList) of
                  {OtherRecord, OtherMsgId, _, _, _} = RecordInfo ->
                     addSubRec(RecordInfo, IsForBin),
                     VStr = <<"\tcase IsUndef", UseIsUndefStr/binary, " of\n\t\t0 ->\n\t\t\tV", UseVStr/binary, " = undefined,\n\t\t\tLeftBin", UseLeftBinStr3/binary, " = LeftBin", UseLeftBinStr2/binary,
                     " ;\n\t\t_ ->\n\t\t\t{V", UseVStr/binary, ", LeftBin", UseLeftBinStr3/binary, "} = ", "decodeRec(", (integer_to_binary(OtherMsgId))/binary, ", LeftBin", UseLeftBinStr2/binary, ")\n\tend,\n">>,
                     {false, <<StrAcc/binary, TemStr/binary, IsStr/binary, VStr/binary>>};
                  _ ->
                     io:format("this an Record undefined :~p~n", [OtherRecord]),
                     throw(record_undefined)
               end
         end
         end
      end,

   {LIsSimple, BodyStr} = lists:foldl(FunBody, {false, <<"">>}, FieldList),
   LBodyStr =
      case LIsSimple of
         true ->
            LGetLeftBinStr = getIndexStr(pd_leftBin),
            LUseLeftBinStr = useIndexStr(pd_leftBin),
            <<BodyStr/binary, "LeftBin", LUseLeftBinStr/binary, "/binary>> = LeftBin", LGetLeftBinStr/binary, ",\n">>;
         _ ->
            BodyStr
      end,

   RetStr =
      case IsForBin of
         true ->
            ModName = genProto:msgModule(MsgName),
            HandleName = <<ModName/binary, "Her">>,
            case FieldLen > 0 of
               true ->
                  FunRec =
                     fun(N, Acc) ->
                        <<Acc/binary, ", V", (integer_to_binary(N))/binary>>
                     end,
                  RecStr = lists:foldl(FunRec, <<"">>, lists:seq(1, FieldLen)),
                  <<"\t{", HandleName/binary, ", {", MsgName/binary, RecStr/binary, "}};\n">>;
               _ ->
                  <<"\t{", HandleName/binary, ", {", MsgName/binary, "}};\n">>
            end;
         _ ->
            case FieldLen > 0 of
               true ->
                  FunRec =
                     fun(N, Acc) ->
                        <<Acc/binary, ", V", (integer_to_binary(N))/binary>>
                     end,
                  RecStr = lists:foldl(FunRec, <<"">>, lists:seq(1, FieldLen)),
                  <<"\tMsgRec = {", MsgName/binary, RecStr/binary, "},\n\t{MsgRec, LeftBin", (getIndexStr(pd_leftBin))/binary, "};\n">>;
               _ ->
                  <<"\t{{", MsgName/binary, "}, ", "<<>>};\n">>
            end
      end,
   <<HeadStr/binary, LBodyStr/binary, RetStr/binary>>.

%% 生成：每个 mpdf 模块一个 pbXxx.erl + pbXxx.hrl（hrl 只装本模块 record），
%% protoMsg.hrl 是唯一公共头（类型 + 错误码 + 按依赖序 include 所有模块头），
%% 入口 protoMsg.erl 保持对外 API 不变（转发到各模块）。
genErl(SortedSProtoList, SortedErrList, HrlDir, ErlDir) ->
   initSubRec(),
   %% 环上回边要用 _t() 别名，先按最终输出顺序把「引用点排在自己后面」的类型算出来
   AliasPlan = aliasPlan(SortedSProtoList),
   %% 1) 逐条生成片段，按模块段分流
   {HrlPieces, EncMap, DecMap, MsgNameStr} =
      lists:foldl(
         fun({MsgName, MsgId, FieldList, MsgComment, FieldCmts} = MsgInfo, {HrlAcc, EncAcc, DecAcc, NameAcc}) ->
            Sec = genProto:msgSection(MsgName),
            %% 协议注释放 record 前面，字段注释在行尾右对齐
            FieldsStr =
               case FieldList of
                  [] ->
                     <<"\t">>;
                  _ ->
                     genMsgHrl(FieldList, 1, FieldCmts, <<"">>, maps:get(Sec, AliasPlan, #{}))
               end,
            HrlStr = <<(formatMsgComment(MsgComment))/binary, "-record(", MsgName/binary, ", {\n", FieldsStr/binary, "}).\n">>,
            NameStr = <<"getMsgName(", (integer_to_binary(MsgId))/binary, ")-> ", MsgName/binary, ";\n">>,
            %% genEncodeRec 顺带把「被嵌套引用的 record」登记进 pd_subRec
            EncodeStr = genEncodeRec(MsgInfo, true),
            resetPd(),
            DecodeStr = genDecodeBin(MsgInfo, SortedSProtoList, true),
            {
               [{Sec, MsgName, HrlStr} | HrlAcc],
               mapAppend(Sec, EncodeStr, EncAcc),
               mapAppend(Sec, DecodeStr, DecAcc),
               <<NameAcc/binary, NameStr/binary>>
            }
         end,
         {[], #{}, #{}, <<>>},
         SortedSProtoList
      ),
   %% record 顺序不能照抄协议号序：见 buildHrlMap/2
   HrlMap = buildHrlMap(HrlPieces, SortedSProtoList),
   MsgNameStr2 = <<MsgNameStr/binary, "getMsgName(_) -> undefined.\n\n">>,
   ErrCodeStr = spellErrCodeHrl(SortedErrList, <<>>),

   %% 2) 全量 subEncode / decodeRec：入口用它做跨模块回落的兜底
   SubRecList = getSubRec(),
   initSubSubRec(),
   {AllSubEnc, AllSubDec} = dealSubRec(sortById(SubRecList), SortedSProtoList, <<"">>, <<"">>),

   %% 3) 每个模块写一份 .erl / .hrl
   Groups = genProto:groupBySection(SortedSProtoList),
   Mods = [{pbModName(Sec), Sec, Msgs} || {Sec, Msgs} <- Groups],
   checkModNames(Mods),
   Deps = maps:from_list([{Sec, moduleDeps(Msgs, Sec)} || {_, Sec, Msgs} <- Mods]),
   checkDepCycle(Deps),
   HrlFiles =
      lists:map(
         fun({ModName, Sec, _Msgs}) ->
            {SubEncBin, SubDecBin} = moduleSubFuns(SubRecList, Sec, SortedSProtoList),
            Body =
               <<
                  (moduleErlHeader(ModName))/binary,
                  (helperFuncs())/binary,
                  (mapGet(Sec, EncMap))/binary,
                  "encodeIol(_, _) ->\n\t[].\n\n",
                  "subEncode(RecMsg) ->\n\tsubEncode(erlang:element(1, RecMsg), RecMsg).\n\n",
                  SubEncBin/binary,
                  SubDecBin/binary,
                  (mapGet(Sec, DecMap))/binary,
                  "decodeBin(_, _) ->\n\t{undefinedHer, {}}.\n\n"
               >>,
            do_write_erl(ErlDir, ModName, Body),
            %% 模块头装自己的 record，同时 include 依赖模块的头（单独打开也能编译）
            DepMods = [pbModName(D) || D <- maps:get(Sec, Deps)],
            Hrl = <<
               (moduleHrlHeader(ModName, DepMods))/binary,
               (mapGet(Sec, HrlMap))/binary,
               (aliasTypeLines(maps:get(Sec, AliasPlan, #{})))/binary,
               (moduleHrlFooter())/binary
            >>,
            do_write_hrl(HrlDir, ModName, Hrl),
            {Sec, <<ModName/binary, ".hrl">>}
         end,
         Mods
      ),

   %% 4) 聚合头 protoMsg.hrl：类型 + 错误码 + 按依赖顺序 include 所有模块头。
   %%    顺序很重要：record 的字段类型写成 #comHead{}，被引用的 record 必须先定义
   %%    （Erlang 不允许 record 前向引用），所以这里走拓扑序，依赖排前面。
   HrlBySec = maps:from_list(HrlFiles),
   OrderedSecs = topoSortSections([Sec || {_, Sec, _} <- Mods], Deps),
   IncLines = << <<"-include(\"", (maps:get(Sec, HrlBySec))/binary, "\").\n">> || Sec <- OrderedSecs >>,
   AggHrl = <<
      (moduleHrlHeader(<<"protoMsg">>, []))/binary,
      (typeSection())/binary,
      ErrCodeStr/binary,
      "\n",
      IncLines/binary,
      "\n-endif.\n"
   >>,
   HrlFilename = do_write_hrl(HrlDir, protoMsg, AggHrl),

   %% 6) 入口 protoMsg.erl
   OutputErlStr = <<
      (protoErlHeader())/binary,
      (helperFuncs())/binary,
      (entryApiFuncs())/binary,
      (entryEncodeForwards(SortedSProtoList))/binary,
      AllSubEnc/binary,
      (entryDecodeForwards(SortedSProtoList))/binary,
      AllSubDec/binary,
      MsgNameStr2/binary
   >>,
   ErlFilename = do_write_erl(ErlDir, protoMsg, OutputErlStr),

   io:format("protoConvert hrl dir : ~s ~n", [HrlDir]),
   io:format("protoConvert erl dir : ~s ~n", [ErlDir]),
   io:format("protoConvert to hrl file ~s succ.~n", [HrlFilename]),
   io:format("protoConvert to erl file ~s succ.~n", [ErlFilename]),
   io:format("protoConvert erl modules: ~s~n", [[[M, " "] || {M, _, _} <- Mods]]),
   ok.

%% 段名 -> Erlang 模块名：pb + 小驼峰。0_test -> pbTest、1_error -> pbError、common -> pbCommon
%% 规则统一放在 genProto，四种语言共用同一套文件名。
pbModName(Section) -> genProto:pbModName(Section).

mapAppend(Key, Bin, Map) ->
   maps:update_with(Key, fun(V) -> <<V/binary, Bin/binary>> end, Bin, Map).

mapGet(Key, Map) ->
   maps:get(Key, Map, <<>>).

sortById(List) ->
   lists:sort(fun({_, A, _, _, _}, {_, B, _, _, _}) -> A < B end, List).

%% 单模块的 .erl 头：只 include 聚合头 protoMsg.hrl（里面有类型 + 错误码 + 所有模块
%% 的 record），编解码宏直接内联一份，热路径不跨模块。
moduleErlHeader(ModName) ->
   <<(genProto:buildStamp(<<"%%">>))/binary,
     "-module(", ModName/binary, ").\n\n"
     "-include(\"protoMsg.hrl\").\n",
     (macroSection())/binary,
     "\n-compile([nowarn_unused_vars, nowarn_unused_function]).\n\n"
     "-export([encodeIol/2, subEncode/1, subEncode/2, decodeRec/2, decodeBin/2]).\n\n">>.

%% 入口的 encodeIol/2 转发：签名不变，按协议名路由到所属模块
entryEncodeForwards(SortedSProtoList) ->
   Lines =
      [
         begin
            Mod = pbModName(genProto:msgSection(Name)),
            <<"encodeIol(", Name/binary, ", M) -> ", Mod/binary, ":encodeIol(", Name/binary, ", M);\n">>
         end
       || {Name, _, _, _, _} <- SortedSProtoList
      ],
   <<(iolist_to_binary(Lines))/binary, "encodeIol(_, _) ->\n\t[].\n\n">>.

%% 入口的 decodeBin/2 转发：按 MsgId 路由，保持原返回值 {Handler, Tuple}
entryDecodeForwards(SortedSProtoList) ->
   Lines =
      [
         begin
            IdBin = integer_to_binary(MsgId),
            Mod = pbModName(genProto:msgSection(Name)),
            <<"decodeBin(", IdBin/binary, ", M) -> ", Mod/binary, ":decodeBin(", IdBin/binary, ", M);\n">>
         end
       || {Name, MsgId, _, _, _} <- SortedSProtoList
      ],
   <<(iolist_to_binary(Lines))/binary, "decodeBin(_, _) ->\n\t{undefinedHer, {}}.\n\n">>.

%% 本模块自己的 subEncode/2 与 decodeRec/2 子句；跨模块的交给入口兜底
moduleSubFuns(SubRecList, Sec, SortedSProtoList) ->
   Mine = [{N, I, F, C, FC} || {N, I, F, C, FC} <- SubRecList, genProto:msgSection(N) =:= Sec],
   initSubSubRec(),
   {SubEnc, SubDec} = genSubClauses(sortById(Mine), SortedSProtoList, <<>>, <<>>, Sec),
   {
      <<SubEnc/binary, "subEncode(Name, Tuple) ->\n\tprotoMsg:subEncode(Name, Tuple).\n\n">>,
      <<SubDec/binary, "decodeRec(MsgId, Bin) ->\n\tprotoMsg:decodeRec(MsgId, Bin).\n\n">>
   }.

genSubClauses([], SortedSProtoList, EncAcc, DecAcc, Sec) ->
   NewAdd = [{N, I, F, C, FC} || {N, I, F, C, FC} <- getSubSubRec(), genProto:msgSection(N) =:= Sec],
   case NewAdd of
      [] ->
         {EncAcc, DecAcc};
      _ ->
         initSubSubRec(),
         genSubClauses(sortById(NewAdd), SortedSProtoList, EncAcc, DecAcc, Sec)
   end;
genSubClauses([MsgInfo | Rest], SortedSProtoList, EncAcc, DecAcc, Sec) ->
   EncodeStr = genEncodeRec(MsgInfo, false),
   resetPd(),
   DecodeStr = genDecodeBin(MsgInfo, SortedSProtoList, false),
   genSubClauses(Rest, SortedSProtoList, <<EncAcc/binary, EncodeStr/binary>>, <<DecAcc/binary, DecodeStr/binary>>, Sec).

%% 模块名冲突：去掉数字前缀后重名（0_test 和 1_test 都叫 pbTest）
checkModNames(Mods) ->
   Names = [M || {M, _, _} <- Mods],
   case length(Names) =:= length(lists:usort(Names)) of
      true ->
         ok;
      _ ->
         io:format("模块名冲突（去掉数字前缀后重名，请改 mpdf 文件名）: ~p~n", [Names]),
         throw(erl_module_name_conflict)
   end.

%% 依赖图的拓扑序（被依赖的排前面）。record 字段里写 #comHead{} 要求 comHead
%% 先定义，所以 protoMsg.hrl include 各模块头的顺序必须走这个序。
topoSortSections(Secs, Deps) ->
   {Acc, _} = lists:foldl(
      fun(Sec, {A, Seen}) -> topoVisit(Sec, Deps, A, Seen) end,
      {[], #{}},
      Secs
   ),
   lists:reverse(Acc).

topoVisit(Sec, Deps, Acc, Seen) ->
   case maps:is_key(Sec, Seen) of
      true ->
         {Acc, Seen};
      false ->
         Seen1 = maps:put(Sec, true, Seen),
         {Acc1, Seen2} = lists:foldl(
            fun(D, {A, S}) -> topoVisit(D, Deps, A, S) end,
            {Acc, Seen1},
            maps:get(Sec, Deps, [])
         ),
         {[Sec | Acc1], Seen2}
   end.

%% @doc 每个模块里需要退成 `X_t()` 的类型名集合。
%% 输出顺序按模块内拓扑序排完之后，仍有一条边指向「排在自己后面（不含自己）」的，
%% 只可能是环上的回边 —— 排序解决不了，只能靠类型别名（-type 支持前向引用）。
%% 自引用不在其中：`-record(a, {x :: #a{}})` 是合法 Erlang（定义时名字已注册），实测可编译。
aliasPlan(SortedSProtoList) ->
   DepGraph = maps:from_list([{Name, fieldRefNames(FL)} || {Name, _, FL, _, _} <- SortedSProtoList]),
   maps:from_list([
      {Sec, modAliasSet(Msgs, DepGraph)}
      || {Sec, Msgs} <- genProto:groupBySection(SortedSProtoList)
   ]).

modAliasSet(Msgs, DepGraph) ->
   Names = [N || {N, _, _, _, _} <- Msgs],
   Pos = maps:from_list(lists:zip(topoMsgs(Names, DepGraph), lists:seq(1, length(Names)))),
   lists:foldl(
      fun({Name, _, FieldList, _, _}, Acc) ->
         lists:foldl(
            fun(Type, A) ->
               IsLater =
                  Type =/= Name
                  andalso lists:member(Type, Names)
                  andalso maps:get(Type, Pos, 0) > maps:get(Name, Pos, 0),
               case IsLater of
                  true -> maps:put(Type, true, A);
                  false -> A
               end
            end,
            Acc,
            fieldRefNames(FieldList)
         )
      end,
      #{},
      Msgs
   ).

%% 别名类型定义：紧跟在模块 record 之后、-endif 之前
aliasTypeLines(AliasSet) ->
   case lists:sort(maps:keys(AliasSet)) of
      [] ->
         <<>>;
      Names ->
         Lines = lists:foldl(
            fun(N, A) -> <<A/binary, "-type ", N/binary, "_t() :: #", N/binary, "{}.\n">> end,
            <<>>,
            Names
         ),
         <<"\n", Lines/binary>>
   end.

%% @doc 每个模块的 hrl body：record 按「本模块内」的依赖拓扑序输出。
%% record 的字段类型写成 #other{}，Erlang 要求 other 在引用点之前已定义（record 没有
%% 前向引用），所以不能直接照抄协议号序 —— 协议号靠后的 record 完全可能被靠前的引用。
%% 跨模块的依赖由 protoMsg.hrl 的 include 顺序解决（见 topoSortSections/2），这里只排
%% 模块内部；成环时拓扑序排不干净，剩下的回边由 aliasPlan/1 退成 _t() 别名注解。
buildHrlMap(HrlPieces, SortedSProtoList) ->
   ByName = maps:from_list([{Name, Str} || {_Sec, Name, Str} <- HrlPieces]),
   DepGraph = maps:from_list([
      {Name, fieldRefNames(FieldList)}
      || {Name, _, FieldList, _, _} <- SortedSProtoList
   ]),
   maps:from_list([
      {Sec, << <<(maps:get(Name, ByName, <<>>))/binary>> || Name <- topoMsgs([N || {N, _, _, _, _} <- Msgs], DepGraph) >>}
      || {Sec, Msgs} <- genProto:groupBySection(SortedSProtoList)
   ]).

%% 模块内 record 拓扑序：被引用的排前面，同层按协议号序（Names 本身就是协议号序）。
topoMsgs(Names, Graph) ->
   {Acc, _} = lists:foldl(
      fun(Name, {A, Seen}) -> topoMsgVisit(Name, Graph, Names, A, Seen) end,
      {[], #{}},
      Names
   ),
   lists:reverse(Acc).

topoMsgVisit(Name, Graph, Names, Acc, Seen) ->
   case maps:is_key(Name, Seen) of
      true ->
         {Acc, Seen};
      false ->
         Seen1 = maps:put(Name, true, Seen),
         %% 指向别的模块的依赖不在这里展开，交给 include 顺序
         Deps = [D || D <- maps:get(Name, Graph, []), lists:member(D, Names)],
         {Acc1, Seen2} = lists:foldl(
            fun(D, {A, S}) -> topoMsgVisit(D, Graph, Names, A, S) end,
            {Acc, Seen1},
            Deps
         ),
         {[Name | Acc1], Seen2}
   end.

%% 模块间 record 依赖：本模块字段里引用到的其他模块
moduleDeps(Msgs, SelfSec) ->
   RefNames = lists:usort(lists:append([fieldRefNames(FieldList) || {_, _, FieldList, _, _} <- Msgs])),
   Secs = lists:usort([genProto:msgSection(N) || N <- RefNames]),
   lists:sort([S || S <- Secs, S =/= SelfSec, S =/= <<"(unknown)">>]).

fieldRefNames(FieldList) ->
   lists:usort(lists:append([typeRefNames(T) || F <- FieldList, T <- fieldTypes(F)])).

fieldTypes({oneof, _Name, Branches}) when is_list(Branches) ->
   [T || {T, _} <- Branches];
fieldTypes({TypeStr, _FieldName}) ->
   [TypeStr];
fieldTypes(TypeStr) when is_binary(TypeStr) ->
   [TypeStr];
fieldTypes(_) ->
   [].

typeRefNames(<<"list[", Rest/binary>>) ->
   [Sub | _] = binary:split(Rest, <<"]">>),
   typeRefNames(Sub);
typeRefNames(<<"map<", _/binary>> = MapType) ->
   {KType, VType} = gErlField:parseMapType(MapType),
   typeRefNames(KType) ++ typeRefNames(VType);
typeRefNames(TypeStr) ->
   case gErlField:isBaseType(TypeStr) of
      true -> [];
      _ -> [TypeStr]
   end.

%% 依赖成环时 record 互相引用，include 无法解开（guard 会截断），直接报错
checkDepCycle(Deps) ->
   lists:foreach(fun(Sec) -> dfsDep(Sec, Deps, []) end, maps:keys(Deps)).

dfsDep(Sec, Deps, Path) ->
   case lists:member(Sec, Path) of
      true ->
         io:format("mpdf 模块出现循环引用，无法拆分 hrl: ~p~n", [lists:reverse([Sec | Path])]),
         throw(erl_module_dep_cycle);
      _ ->
         lists:foreach(fun(D) -> dfsDep(D, Deps, [Sec | Path]) end, maps:get(Sec, Deps, []))
   end.

dealSubRec([], SortedSProtoList, SubEncodeAcc, SubDecodeAcc) ->
   case getSubSubRec() of
      [] ->
         {<<SubEncodeAcc/binary, "subEncode(_, _) ->\n\t[].\n\n">>, <<SubDecodeAcc/binary, "decodeRec(_, _) ->\n\t{{}, <<>>}.\n\n">>};
      NewAddList ->
         initSubSubRec(),
         SortedSubRecList = lists:sort(fun({_Name1, MessageId1, _FieldList1, _, _}, {_Name2, MessageId2, _FieldList2, _, _}) -> MessageId1 < MessageId2 end, NewAddList),
         dealSubRec(SortedSubRecList, SortedSProtoList, SubEncodeAcc, SubDecodeAcc)
   end;
dealSubRec([MsgInfo | SubRecList], SortedSProtoList, SubEncodeAcc, SubDecodeAcc) ->
   EncodeStr = genEncodeRec(MsgInfo, false),
   resetPd(),
   DecodeStr = genDecodeBin(MsgInfo, SortedSProtoList, false),
   dealSubRec(SubRecList, SortedSProtoList, <<SubEncodeAcc/binary, EncodeStr/binary>>, <<SubDecodeAcc/binary, DecodeStr/binary>>).

closeSimplePrefix(true) ->
   GetLeftBinStr1 = getIndexStr(pd_leftBin),
   UseLeftBinStr1 = useIndexStr(pd_leftBin),
   <<"LeftBin", UseLeftBinStr1/binary, "/binary>> = LeftBin", GetLeftBinStr1/binary, ",\n">>;
closeSimplePrefix(_) ->
   <<"">>.

noteRecordType(TypeStr, SortedSProtoList, IsForBin) ->
   case TypeStr of
      <<"list[", LeftStr/binary>> ->
         [SubTypeStr | _] = re:split(LeftStr, <<"\\]">>, [{return, binary}]),
         noteRecordType(SubTypeStr, SortedSProtoList, IsForBin);
      <<"map<", _/binary>> ->
         {KType, VType} = gErlField:parseMapType(TypeStr),
         noteRecordType(KType, SortedSProtoList, IsForBin),
         noteRecordType(VType, SortedSProtoList, IsForBin);
      _ ->
         case gErlField:isBaseType(TypeStr) of
            true ->
               ok;
            _ ->
               case lists:keyfind(TypeStr, 1, SortedSProtoList) of
                  false ->
                     io:format("this an Record undefined :~p~n", [TypeStr]),
                     throw(record_undefined);
                  RecordInfo ->
                     addSubRec(RecordInfo, IsForBin)
               end
         end
   end.

%% 解码单个字段值：InBin -> Val + OutBin（用于 map 元素 / oneof 分支）
genFieldDecode(<<"bool">>, InBin, OutBin, Val, _Sorted, _IsForBin) ->
   Tmp = <<"Bool", Val/binary>>,
   <<"<<", Tmp/binary, ":8/big-unsigned, ", OutBin/binary, "/binary>> = ", InBin/binary, ", ", Val/binary, " = ", Tmp/binary, " =:= 1">>;
genFieldDecode(<<"int8">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":8/big-signed, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"uint8">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":8/big-unsigned, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"int16">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":16/big-signed, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"uint16">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":16/big-unsigned, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"int32">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":32/big-signed, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"uint32">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":32/big-unsigned, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"int64">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":64/big-signed, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"uint64">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":64/big-unsigned, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"float">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":32/big-float, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"double">>, InBin, OutBin, Val, _, _) ->
   <<"<<", Val/binary, ":64/big-float, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"string">>, InBin, OutBin, Val, _, _) ->
   UseLen = useIndexStr(pd_len),
   <<"<<Len", UseLen/binary, ":16/big-unsigned, ", Val/binary, ":Len", UseLen/binary, "/binary, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"binary">>, InBin, OutBin, Val, _, _) ->
   UseLen = useIndexStr(pd_len),
   <<"<<Len", UseLen/binary, ":16/big-unsigned, ", Val/binary, ":Len", UseLen/binary, "/binary, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"bytes">>, InBin, OutBin, Val, _, _) ->
   UseLen = useIndexStr(pd_len),
   <<"<<Len", UseLen/binary, ":32/big-unsigned, ", Val/binary, ":Len", UseLen/binary, "/binary, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"integer">>, InBin, OutBin, Val, _, _) ->
   UseBits = useIndexStr(pd_intBits),
   <<"<<IntBits", UseBits/binary, ":8, ", Val/binary, ":IntBits", UseBits/binary, "/big-signed, ", OutBin/binary, "/binary>> = ", InBin/binary>>;
genFieldDecode(<<"number">>, InBin, OutBin, Val, _, _) ->
   UseBits = useIndexStr(pd_numBits),
   <<"<<NumBits", UseBits/binary, ":8, NumBin", UseBits/binary, "/binary>> = ", InBin/binary, ", {", Val/binary, ", ", OutBin/binary, "} = case NumBits", UseBits/binary, " of 33 -> <<NumF:32/big-float, NumBin2/binary>> = NumBin", UseBits/binary, ", {NumF, NumBin2}; 65 -> <<NumD:64/big-float, NumBin2/binary>> = NumBin", UseBits/binary, ", {NumD, NumBin2}; _ -> <<", Val/binary, ":NumBits", UseBits/binary, "/big-signed, NumBin2/binary>> = NumBin", UseBits/binary, ", {", Val/binary, ", NumBin2} end">>;
genFieldDecode(<<"list[", LeftStr/binary>>, InBin, OutBin, Val, Sorted, IsForBin) ->
   [SubTypeStr | _] = re:split(LeftStr, <<"\\]">>, [{return, binary}]),
   noteRecordType(SubTypeStr, Sorted, IsForBin),
   UseLen = useIndexStr(pd_len),
   UseListBin = useIndexStr(pd_listBin),
   LB0 = <<"LB0", Val/binary>>,
   LB1 = <<"LB1", Val/binary>>,
   LE = <<"LE", Val/binary>>,
   ElemDec = genFieldDecode(SubTypeStr, LB0, LB1, LE, Sorted, IsForBin),
   <<"<<Len", UseLen/binary, ":16/big-unsigned, ListBin", UseListBin/binary, "/binary>> = ", InBin/binary, ", {", Val/binary, ", ", OutBin/binary, "} = (fun DeL(0, __LB, __Acc) -> {lists:reverse(__Acc), __LB}; DeL(__N, ", LB0/binary, ", __Acc) -> ", ElemDec/binary, ", DeL(__N - 1, ", LB1/binary, ", [", LE/binary, " | __Acc]) end)(Len", UseLen/binary, ", ListBin", UseListBin/binary, ", [])">>;
genFieldDecode(<<"map<", _/binary>> = MapType, InBin, OutBin, Val, Sorted, IsForBin) ->
   {KType, VType} = gErlField:parseMapType(MapType),
   noteRecordType(KType, Sorted, IsForBin),
   noteRecordType(VType, Sorted, IsForBin),
   UseLen = useIndexStr(pd_len),
   MB0 = <<"MB0", Val/binary>>,
   MB1 = <<"MB1", Val/binary>>,
   MB2 = <<"MB2", Val/binary>>,
   {MK, MV} = gErlField:mapKVVars(Val),
   EntryDec = genMapEntryDecode(KType, VType, MK, MV, MB0, MB1, MB2, Sorted, IsForBin),
   <<"<<Len", UseLen/binary, ":16/big-unsigned, MapBin", Val/binary, "/binary>> = ", InBin/binary, ", {", Val/binary, ", ", OutBin/binary, "} = (fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> ", EntryDec/binary, ", DeMap(N - 1, MapBin2, maps:put(", MK/binary, ", ", MV/binary, ", MapAcc)) end)(Len", UseLen/binary, ", MapBin", Val/binary, ", #{})">>;
genFieldDecode(RecordType, InBin, OutBin, Val, Sorted, IsForBin) ->
   case lists:keyfind(RecordType, 1, Sorted) of
      {RecordType, MsgId, _, _, _} = Info ->
         addSubRec(Info, IsForBin),
         <<"{", Val/binary, ", ", OutBin/binary, "} = decodeRec(", (integer_to_binary(MsgId))/binary, ", ", InBin/binary, ")">>;
      _ ->
         io:format("this an Record undefined :~p~n", [RecordType]),
         throw(record_undefined)
   end.

genMapEntryDecode(KType, VType, MK, MV, InBin, MidBin, OutBin, Sorted, IsForBin) ->
   KDec = genFieldDecode(KType, InBin, MidBin, MK, Sorted, IsForBin),
   VDec = genFieldDecode(VType, MidBin, OutBin, MV, Sorted, IsForBin),
   <<KDec/binary, ", ", VDec/binary>>.

genMapDecodeLoop(KType, VType, MK, MV, LenVar, InBinVar, Sorted, IsForBin) ->
   EntryDec = genMapEntryDecode(KType, VType, MK, MV, <<"MapBin">>, <<"MapBin1">>, <<"MapBin2">>, Sorted, IsForBin),
   <<"(fun DeMap(0, MapBin, MapAcc) -> {MapAcc, MapBin}; DeMap(N, MapBin, MapAcc) -> ", EntryDec/binary, ", DeMap(N - 1, MapBin2, maps:put(", MK/binary, ", ", MV/binary, ", MapAcc)) end)(", LenVar/binary, ", ", InBinVar/binary, ", #{})">>.

decodeMapField(MapType, IsSimple, StrAcc, SortedSProtoList, IsForBin) ->
   {KType, VType} = gErlField:parseMapType(MapType),
   noteRecordType(KType, SortedSProtoList, IsForBin),
   noteRecordType(VType, SortedSProtoList, IsForBin),
   TemStr = closeSimplePrefix(IsSimple),
   UseLenStr = useIndexStr(pd_len),
   GetLeftBinStr = getIndexStr(pd_leftBin),
   UseLeftBinStr = useIndexStr(pd_leftBin),
   UseVStr = useIndexStr(pd_v),
   UseLeftBinStr2 = useIndexStr(pd_leftBin),
   FieldVar = <<"V", UseVStr/binary>>,
   LenStr = <<"\t<<Len", UseLenStr/binary, ":16/big-unsigned, LeftBin", UseLeftBinStr/binary, "/binary>> = LeftBin", GetLeftBinStr/binary, ",\n">>,
   {MK, MV} = gErlField:mapKVVars(FieldVar),
   LoopStr = genMapDecodeLoop(KType, VType, MK, MV, <<"Len", UseLenStr/binary>>, <<"LeftBin", UseLeftBinStr/binary>>, SortedSProtoList, IsForBin),
   MapStr = <<"\t{", FieldVar/binary, ", LeftBin", UseLeftBinStr2/binary, "} = ", LoopStr/binary, ",\n">>,
   {false, <<StrAcc/binary, TemStr/binary, LenStr/binary, MapStr/binary>>}.

decodeOneofField(Branches, IsSimple, StrAcc, SortedSProtoList, IsForBin) ->
   lists:foreach(fun({TypeStr, _}) -> noteRecordType(TypeStr, SortedSProtoList, IsForBin) end, Branches),
   TemStr = closeSimplePrefix(IsSimple),
   UseTagStr = useIndexStr(pd_bool),
   GetLeftBinStr = getIndexStr(pd_leftBin),
   UseLeftBinStr = useIndexStr(pd_leftBin),
   UseVStr = useIndexStr(pd_v),
   UseLeftBinStr2 = useIndexStr(pd_leftBin),
   FieldVar = <<"V", UseVStr/binary>>,
   TemV = <<"TemV", UseVStr/binary>>,
   TagStr = <<"\t<<OneofTag", UseTagStr/binary, ":8/big-unsigned, LeftBin", UseLeftBinStr/binary, "/binary>> = LeftBin", GetLeftBinStr/binary, ",\n">>,
   Cases = buildOneofDecodeCases(Branches, 1, UseLeftBinStr, UseLeftBinStr2, FieldVar, TemV, SortedSProtoList, IsForBin, <<>>),
   CaseStr = <<"\tcase OneofTag", UseTagStr/binary, " of\n\t\t0 ->\n\t\t\t", FieldVar/binary, " = undefined,\n\t\t\tLeftBin", UseLeftBinStr2/binary, " = LeftBin", UseLeftBinStr/binary, ";\n", Cases/binary, "\t\t_ ->\n\t\t\t", FieldVar/binary, " = undefined,\n\t\t\tLeftBin", UseLeftBinStr2/binary, " = LeftBin", UseLeftBinStr/binary, ",\n\t\t\tthrow({invalid_oneof_tag, OneofTag", UseTagStr/binary, "})\n\tend,\n">>,
   {false, <<StrAcc/binary, TemStr/binary, TagStr/binary, CaseStr/binary>>}.

buildOneofDecodeCases([], _Tag, _InBinIdx, _OutBinIdx, _FieldVar, _TemV, _Sorted, _IsForBin, Acc) ->
   Acc;
buildOneofDecodeCases([{TypeStr, BranchName} | Rest], Tag, InBinIdx, OutBinIdx, FieldVar, TemV, Sorted, IsForBin, Acc) ->
   TagBin = integer_to_binary(Tag),
   Dec = genFieldDecode(TypeStr, <<"LeftBin", InBinIdx/binary>>, <<"LeftBin", OutBinIdx/binary>>, TemV, Sorted, IsForBin),
   Case = <<"\t\t", TagBin/binary, " ->\n\t\t\t", Dec/binary, ",\n\t\t\t", FieldVar/binary, " = {", BranchName/binary, ", ", TemV/binary, "};\n">>,
   buildOneofDecodeCases(Rest, Tag + 1, InBinIdx, OutBinIdx, FieldVar, TemV, Sorted, IsForBin, <<Acc/binary, Case/binary>>).

%% Mod 既可能是 atom(protoMsg)，也可能是 binary(pbTest)
modFile(Mod, Ext) when is_atom(Mod) ->
   <<(atom_to_binary(Mod, utf8))/binary, Ext/binary>>;
modFile(Mod, Ext) ->
   <<Mod/binary, Ext/binary>>.

%% 落盘统一走 genProto:writeOut/2：填内容指纹 + 内容没变就不写（不动 mtime）
do_write_hrl(OutDir, Mod, BinStr) ->
   Filename = filename:join(OutDir, modFile(Mod, <<".hrl">>)),
   ok = genProto:writeOut(Filename, BinStr),
   Filename.

do_write_erl(OutDir, Mod, BinStr) ->
   Filename = filename:join(OutDir, modFile(Mod, <<".erl">>)),
   case genProto:writeOut(Filename, BinStr) of
      ok ->
         ok;
      _Ret ->
         io:format("write to erl file error:~p ~n", [_Ret])
   end,
   Filename.

