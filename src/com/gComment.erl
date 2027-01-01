%% @doc 各语言生成器共用的注释拼装工具。
%%
%% mpdf 里的注释在 protoParse 阶段就被拆成两份：
%%   MsgComment :: binary()                 协议名上方那段注释（多行用 \n 连接）
%%   FieldCmts  :: #{FieldName => binary()} 字段 `;` 行尾的注释
%% 这里的函数负责把它们按目标语言的注释文法拼回去：
%%   C# 类级 `/// <summary>...`（XML 转义）、字段级行尾 `// `
%%   TS 类级 `/** ... */`（JSDoc）、字段级行尾 `// `
%%   Lua 类级 `-- ...`、字段级行尾 `-- `
%% 所有函数只拼 ASCII 注释符，中文一律来自解析结果的 UTF-8 二进制，
%% 避免在二进制字面量里直接写中文被按低 8 位截断。
-module(gComment).

-export([
   field/2
   , trail/4
   , csDoc/1
   , tsDoc/1
   , luaDoc/1
]).

%% ============================================================================
%% 字段注释
%% ============================================================================

%% @doc 取字段注释：普通字段按字段名查，oneof 按 oneof 名查（与 Erlang hrl 一致）。
%% oneof 在 C#/TS/Lua 里被压成一个 `(tag, value)` 字段，光看名字不知道 tag 含义，
%% 所以在注释后面再补一段分支映射 `[1=gold, 2=coupon]`。
field({oneof, Name, Branches}, FieldCmts) ->
   case {lookup(Name, FieldCmts), branchTags(Branches)} of
      {<<>>, <<>>} ->
         <<>>;
      {Cmt, <<>>} ->
         Cmt;
      {<<>>, Tags} ->
         Tags;
      {Cmt, Tags} ->
         <<Cmt/binary, " [", Tags/binary, "]">>
   end;
field({_TypeStr, Name}, FieldCmts) ->
   lookup(Name, FieldCmts);
field(_Other, _FieldCmts) ->
   <<>>.

%% @doc oneof 分支序号映射 `1=gold, 2=coupon`；分支名为空时返回 <<>>。
branchTags(Branches) ->
   Tagged = lists:zip(lists:seq(1, length(Branches)), [N || {_T, N} <- Branches]),
   iolist_to_binary(lists:join(<<", ">>, [
      <<(integer_to_binary(Idx))/binary, "=", N/binary>> || {Idx, N} <- Tagged
   ])).

lookup(Name, FieldCmts) when is_map(FieldCmts) ->
   case maps:find(Name, FieldCmts) of
      {ok, Cmt} ->
         Cmt;
      error ->
         <<>>
   end;
lookup(_Name, _FieldCmts) ->
   <<>>.

%% ============================================================================
%% 字段行尾注释
%% ============================================================================

%% @doc 给一组成员声明行挂行尾注释。
%% Lines   :: [binary()]  每行一条（尾部换行可有可无）
%% Fields  :: [field()]   与 Lines 一一对应
%% Prefix  :: binary()    注释符，C#/TS 用 `//`，Lua 用 `--`
%% 注释列按「有注释的行」里最宽的那行 +2 对齐；没注释的行不补尾随空格。
trail(Lines, Fields, FieldCmts, Prefix) ->
   Pairs = lists:zip([chomp(L) || L <- Lines], [field(F, FieldCmts) || F <- Fields]),
   Column = commentColumn(Pairs),
   [joinTrail(Line, Cmt, Prefix, Column) || {Line, Cmt} <- Pairs].

commentColumn(Pairs) ->
   Commented = [L || {L, C} <- Pairs, C =/= <<>>],
   case Commented of
      [] -> 0;
      _ -> lists:max([width(L) || L <- Commented]) + 2
   end.

joinTrail(Line, <<>>, _Prefix, _Column) ->
   <<Line/binary, "\n">>;
joinTrail(Line, Cmt, Prefix, Column) ->
   PadLen = erlang:max(Column - width(Line), 1),
   <<Line/binary, (spaces(PadLen))/binary, Prefix/binary, " ", Cmt/binary, "\n">>.

%% ============================================================================
%% 类/消息级注释块
%% ============================================================================

%% @doc C# 文档注释：`/// <summary>` 块（放在 class 前一行，IDE 悬停可见）。
csDoc(<<>>) ->
   <<>>;
csDoc(Cmt) ->
   iolist_to_binary([
      <<"\t/// <summary>\n">>,
      [<<"\t/// ", (docLine(L))/binary>> || L <- [xmlEscape(Line) || Line <- splitLines(Cmt)]],
      <<"\t/// </summary>\n">>
   ]).

%% @doc TS 文档注释：JSDoc `/** ... */` 块。
tsDoc(<<>>) ->
   <<>>;
tsDoc(Cmt) ->
   iolist_to_binary([
      <<"/**\n">>,
      [<<" * ", (docLine(L))/binary>> || L <- [jsDocEscape(Line) || Line <- splitLines(Cmt)]],
      <<" */\n">>
   ]).

%% @doc Lua 注释块：每行一个 `--`。
luaDoc(<<>>) ->
   <<>>;
luaDoc(Cmt) ->
   iolist_to_binary([joinDoc(<<"--">>, L) || L <- splitLines(Cmt)]).

%% @doc 单行：空行只写注释符，不留尾随空格。
docLine(<<>>) ->
   <<"\n">>;
docLine(Line) ->
   <<Line/binary, "\n">>.

joinDoc(Prefix, <<>>) ->
   <<Prefix/binary, "\n">>;
joinDoc(Prefix, Line) ->
   <<Prefix/binary, " ", Line/binary, "\n">>.

%% ============================================================================
%% 内部工具
%% ============================================================================

splitLines(Cmt) ->
   binary:split(Cmt, <<"\n">>, [global]).

chomp(Bin) ->
   case Bin of
      <<Head:(byte_size(Bin) - 1)/binary, "\n">> ->
         Head;
      _ ->
         Bin
   end.

%% 按字符数算宽度（tab 记 1 列，与 Erlang hrl 的对齐算法保持一致）
width(BinStr) ->
   try
      length(unicode:characters_to_list(BinStr))
   catch
      _:_ ->
         byte_size(BinStr)
   end.

spaces(0) ->
   <<>>;
spaces(N) ->
   binary:copy(<<" ">>, N).

%% XML 文档注释里的 & < > 必须转义，否则 csc 报 CS1570（XML 注释格式错误）
xmlEscape(Bin) ->
   E1 = binary:replace(Bin, <<"&">>, <<"&amp;">>, [global]),
   E2 = binary:replace(E1, <<"<">>, <<"&lt;">>, [global]),
   binary:replace(E2, <<">">>, <<"&gt;">>, [global]).

%% JSDoc 里出现 */ 会提前结束注释块
jsDocEscape(Bin) ->
   binary:replace(Bin, <<"*/">>, <<"*\\/">>, [global]).
