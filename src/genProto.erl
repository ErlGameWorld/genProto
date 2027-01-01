-module(genProto).

-include("genDef.hrl").

-define(DefProtoDir, "./").
-define(DefErlDir, "./").
-define(DefHrlDir, "./").

-export([main/1]).

-export([
	convertFile/1
	, convert/1
	, convertDir/0
	, convertDir/1
	, buildStamp/1
	, writeOut/2
	, msgModule/1
	, msgSection/1
	, pbModName/1
	, groupBySection/1
	, printHelp/0
]).

main(Args) ->
	case Args of
		[] ->
			printHelp();
		["-h"] ->
			printHelp();
		_ ->
			convertDir(Args)
	end.

printHelp() ->
	io:format(
		"Usage:~n"
		"  genProto [ProtoDir] [Lang OutDir ...]~n"
		"  genProto help | -h | --help~n"
		"~n"
		"Arguments:~n"
		"  ProtoDir   Directory containing .mpdf files (default: ./)~n"
		"~n"
		"Language options (can be chained):~n"
		"  all  OutDir              Generate erl + cs + lua + ts into OutDir~n"
		"  erl  HrlDir ErlDir       Generate Erlang .hrl and .erl~n"
		"  cs   CsDir               Generate C#~n"
		"  lua  LuaDir              Generate Lua (Lua 5.3+, string.pack)~n"
		"  lua51 LuaDir             Generate Lua (Lua 5.1 / LuaJIT 2.1, bit+ffi)~n"
		"  ts   TsDir               Generate TypeScript~n"
		"  dump_proto               Pretty-print all SortedSProtoList~n"
		"  dump_ecode               Pretty-print all SortedErrList~n"
		"~n"
		"Examples:~n"
		"  genProto~n"
		"  genProto proto all ./out~n"
		"  genProto proto erl ./erl ./erl ts ./ts cs ./cs lua ./lua~n"
		"  genProto proto lua51 ./lua51~n"
		"  genProto proto dump_proto~n"
		"  genProto proto dump_proto erl ./erl ./erl~n"
		"  genProto help~n"
	).


convertFile(File) ->
	erlang:erase(),
	erlang:put(pd_errlist, []),
	erlang:put(pd_handler, []),
	case filename:extension(File) == ".mpdf" of
		true ->
			io:format("Convert proto msg file: ~s ~n", [File]),
			BaseName = filename:basename(File, ".mpdf"),
			[ModIndex, ModName] = re:split(BaseName, "_"),
			Index = binary_to_integer(ModIndex),
			Path = ledgerPath(filename:dirname(File)),
			Lg0 =
				case loadLedger(Path) of
					none -> emptyLedger();
					{ok, Lg} -> Lg
				end,
			%% pd_messageid 从 1 起只做「文件内序号」：最终 id 由账本按名字分配，
			%% 跨模块的先后由 assignMsgIds/3 用模块索引排序，跟数值前缀无关。
			erlang:put(pd_messageid, 1),
			erlang:put(pd_handler, [{Index, ModName} | erlang:get(pd_handler)]),
			erlang:put(pd_errcodeid, nextId(maps:get(err, Lg0))),
			erlang:put(pd_errledger, maps:get(err, Lg0)),
			SProto = guardParse(File, protoParse:parseFile(File)),
			%% 单文件入口也记下协议所属模块，生成阶段要靠它取 Handler 名
			erlang:put(pd_msgmod, maps:from_list([{MsgName, ModName} || {MsgName, _, _, _, _} <- SProto])),
			ErrCode = erlang:get(pd_errlist),
			Handler = erlang:get(pd_handler),
			ModKey = unicode:characters_to_binary(BaseName),
			MsgModMap = maps:from_list([{MsgName, ModKey} || {MsgName, _, _, _, _} <- SProto]),
			ErrModMap = maps:from_list([{ErrName, ModKey} || {ErrName, _, _} <- ErrCode]),
			{SProto1, _, _} = applyLedger(Path, Lg0, SProto, ErrCode, MsgModMap, ErrModMap),
			{SProto1, Handler, ErrCode};
		_ ->
			io:format("not proto msg file: ~s ~n", [File])
	end.

convert(Args) ->
	convertDir(Args).

convertDir() ->
	convertDir(["./", "all", "./"]).
convertDir([ProtoDir | LeftArgs0]) ->
	erlang:erase(),
	erlang:put(pd_errlist, []),
	erlang:put(pd_handler, []),
	LeftArgs = LeftArgs0,
	Path = ledgerPath(ProtoDir),
	%% 账本必须在解析之前读出来：错误码 id 是解析阶段按账本分配的
	Lg0 =
		case loadLedger(Path) of
			none -> emptyLedger();
			{ok, Lg} -> Lg
		end,
	ErrIds0 = maps:get(err, Lg0),
	NextErrId = nextId(ErrIds0),
	FunRead =
		fun(File, {ProAcc, ModAcc, ErrModAcc, NextErr, ImpAcc}) ->
			case filename:extension(File) == ".mpdf" of
				true ->
					io:format("Convert proto msg file: ~s ~n", [File]),
					BaseName = filename:basename(File, ".mpdf"),
					{Index, ModName} = parseModFileName(BaseName),
					PrevErrCode = erlang:get(pd_errlist),
					erlang:put(pd_messageid, 1),
					erlang:put(pd_handler, [{Index, ModName} | erlang:get(pd_handler)]),
					%% 错误码：账本里有名字就用旧 id，没有的从「最大 id + 1」开始发
					erlang:put(pd_errcodeid, NextErr),
					erlang:put(pd_errledger, ErrIds0),
					SProto = guardParse(File, protoParse:parseFile(File)),
					%% 文件顶部的 import 声明（解析期写进 pd_imports），下面 erase 前要先取出来
					Imports =
						case erlang:get(pd_imports) of
							undefined -> [];
							ImpList when is_list(ImpList) -> ImpList
						end,
					ErrCode = erlang:get(pd_errlist),
					Handler = erlang:get(pd_handler),
					NextErr1 = erlang:get(pd_errcodeid),
					erlang:erase(),
					erlang:put(pd_errlist, ErrCode),
					erlang:put(pd_handler, Handler),
					%% 三项：协议名、短模块名(handler 用)、账本段名(模块文件名，如 0_test)
					ModKey = unicode:characters_to_binary(BaseName),
					MsgModAcc = [{MsgName, ModName, ModKey} || {MsgName, _, _, _, _} <- SProto] ++ ModAcc,
					%% 本文件新增的错误码(拼接时是前 NewCnt 个)记在它自己的模块名下
					NewCnt = length(ErrCode) - length(PrevErrCode),
					NewErrMods = [{ErrName, ModKey} || {ErrName, _, _} <- lists:sublist(ErrCode, max(NewCnt, 0))],
					{[SProto | ProAcc], MsgModAcc, NewErrMods ++ ErrModAcc, NextErr1, [{ModKey, Imports} | ImpAcc]};
				_ ->
					{ProAcc, ModAcc, ErrModAcc, NextErr, ImpAcc}
			end
		end,

	Files = mpdfFiles(ProtoDir),
	{SProtoListOfList, MsgModTriples, ErrModPairs, _NextErrId, ModImports0} = lists:foldl(FunRead, {[], [], [], NextErrId, []}, Files),
	%% pd_msgmod 要的是短模块名(生成 handler 名)，账本分段要的是完整模块文件名
	MsgModPairs = [{MsgName, ModName} || {MsgName, ModName, _BaseName} <- MsgModTriples],
	MsgSecPairs = [{MsgName, BaseName} || {MsgName, _ModName, BaseName} <- MsgModTriples],
	ErrCodeList = erlang:get(pd_errlist),
	SProtoList0 = lists:append(SProtoListOfList),
	checkDupMsgName(SProtoList0),
	%% import 声明校验必须在写账本之前：跨模块引用不合法时直接中止，不消耗协议号
	checkImports(lists:reverse(ModImports0), SProtoList0, MsgSecPairs),
	%% 协议所属模块名（生成 Erl 的 handler 名要用；id 已不和模块绑定，反推不出来）
	erlang:put(pd_msgmod, maps:from_list(MsgModPairs)),
	%% 协议所属的完整模块段名（0_test 这种），生成物按它拆文件
	erlang:put(pd_msgsec, maps:from_list(MsgSecPairs)),
	{SProtoList, _, _} = applyLedger(
		Path,
		Lg0,
		SProtoList0,
		ErrCodeList,
		maps:from_list(MsgSecPairs),
		maps:from_list(ErrModPairs)
	),

	SortedSProtoList = lists:sort(fun({_Name1, MessageId1, _FieldList1, _, _}, {_Name2, MessageId2, _FieldList2, _, _}) -> MessageId1 < MessageId2 end, SProtoList),
	SortedErrList = lists:sort(fun({_ErrName1, ErrCodeId1, _Desc1}, {_ErrName2, ErrCodeId2, _Desc2}) -> ErrCodeId1 < ErrCodeId2 end, ErrCodeList),
	Res = genProto(LeftArgs, SortedSProtoList, SortedErrList),
	printWriteSummary(),
	Res.

%% @doc 模块文件名 -> {模块索引, 短模块名}。
%% 规范是 `<索引>_<名字>.mpdf`；不带数字前缀的（如公共文件 common.mpdf）
%% 索引记 -1，排在所有带索引的模块之后。
parseModFileName(BaseName) ->
	Bin = unicode:characters_to_binary(BaseName),
	case binary:split(Bin, <<"_">>) of
		[IdxBin, Rest] ->
			case string:to_integer(IdxBin) of
				{N, <<>>} when is_integer(N) -> {N, Rest};
				_ -> {-1, Bin}
			end;
		_ ->
			{-1, Bin}
	end.

%% @doc 列出 .mpdf 并按「模块索引」的数字序升序排。
%% 不能用 filelib:fold_files 原样返回的顺序（它来自 file:list_dir，本身未定义），
%% 更不能按字符串排：'0' < '_'，字符串序会把 "10_x.mpdf" 排到 "1_x.mpdf" 前面。
%% 协议号由 assignMsgIds/3 排过，但错误码 id 是解析阶段就自增发出去的，
%% 所以遍历顺序本身必须是对的，否则错误码发号顺序会跟模块索引反。
mpdfFiles(ProtoDir) ->
	Files = filelib:fold_files(ProtoDir, "\\.mpdf$", true, fun(F, Acc) -> [F | Acc] end, []),
	lists:sort(fun(A, B) -> fileSortKey(A) =< fileSortKey(B) end, Files).

fileSortKey(File) ->
	Base = unicode:characters_to_binary(filename:basename(File, ".mpdf")),
	case binary:split(Base, <<"_">>) of
		[IdxBin, _Rest] ->
			case string:to_integer(IdxBin) of
				{Idx, <<>>} when is_integer(Idx) -> {0, Idx, Base};
				_ -> {1, 0, Base}
			end;
		_ ->
			{1, 0, Base}
	end.

%% ============================================================================
%% 解析结果校验
%% ============================================================================

%% @doc 解析结果校验：成功是 SProtoList；失败时 protoParse 返回元组（含剩余片段
%% 和出错位置），直接报错，避免后面以 bad generator 之类的方式崩掉。
guardParse(_File, SProto) when is_list(SProto) ->
	SProto;
guardParse(File, {_Transformed, Rest, Index}) ->
	abortWith("协议解析失败: ~s~n  出错位置: ~p~n  剩余内容开头: ~p", [File, Index, leading(Rest)]);
guardParse(File, Other) ->
	abortWith("协议解析失败: ~s (~p)", [File, Other]).

leading(Bin) when is_binary(Bin) ->
	binary:part(Bin, 0, min(byte_size(Bin), 60));
leading(Other) ->
	Other.

%% ============================================================================
%% 协议号 / 错误码账本（proto/msgId.lock）
%% ============================================================================
%% id 一旦发出去就不能再变，但模块会拆会合、协议会一直加：
%%   * 每次现算(模块索引 * 段大小 + 序号) -> 加一个协议就把后面全推了；
%%   * 每模块固定预留一段 -> id 很快顶出 16bit，而且单模块放不下还得拆文件。
%% 所以改成账本，把 id 和「名字」绑定（协议名 / 错误码名本来就全局唯一）：
%%   * 账本里有的名字   -> 永远用账本里的 id；
%%   * 账本里没有的名字 -> 取当前最大 id + 1，本次构建结束写回账本；
%%   * 本次构建里没出现的名字 -> 条目保留(id 不回收)，行尾标 unused。
%% 文件本身是两个 Erlang term（协议列表、错误码列表），可以直接读：
%%   {ok, [MsgIdList, ErrCodeList]} = file:consult("proto/msgId.lock").
%% 删掉它重跑 = 按模块顺序重新编号（破坏性变更，客户端服务端要一起发）。

-define(LedgerFile, "msgId.lock").

%% 账本里有、但这次构建里没出现的条目(写回时标 %% unused)，段归属反查不到，归到这个段
-define(UnknownMod, <<"(unknown)">>).

ledgerPath(ProtoDir) ->
	filename:join(ProtoDir, ?LedgerFile).

emptyLedger() ->
	#{msg => #{}, err => #{}}.

%% @doc 读账本：`{ok, Ledger}` 或 `none`。
%% Ledger = #{msg => #{Name=>Id}, err => #{Name=>Id}}
loadLedger(Path) ->
	case file:consult(Path) of
		{ok, Terms} ->
			{ok, parseLedgerTerms(Path, Terms)};
		{error, enoent} ->
			none;
		{error, Reason} ->
			abortWith("账本读取失败(~p): ~s~n"
			"  账本必须是 file:consult 能读的 term 格式: [ [{Name, Id}, ...], [{Name, Id}, ...] ]", [Reason, Path])
	end.

%% @doc 文件里是两个列表 term：协议 [{Name, Id}...]、错误码 [{Name, Id}...]。
%% 段名不进 term：某个协议属于哪个模块，从本次构建的文件名就能反查（pd_msgmod，
%% 生成 handler 名用的就是它）。账本再存一份，协议一搬模块就成了没人维护的脏数据。
%% 所以这里只读名字和 id，分段是写出时按本次构建的模块归属现算的。
parseLedgerTerms(Path, Terms) ->
	{MsgPairs, ErrPairs} =
		case Terms of
			[MsgList, ErrList] when is_list(MsgList), is_list(ErrList) -> {MsgList, ErrList};
			[MsgList] when is_list(MsgList) -> {MsgList, []};
			_ -> abortWith("账本格式应为两个列表 term: [{Name, Id}, ...]. [{Name, Id}, ...]. (~s)", [Path])
		end,
	(emptyLedger())#{
		msg := pairsToMap(Path, MsgPairs),
		err := pairsToMap(Path, ErrPairs)
	}.

pairsToMap(Path, List) ->
	Pairs = [{toName(Path, element(1, T)), toId(Path, element(2, T))} || T <- List, is_tuple(T), tuple_size(T) >= 2],
	Names = [Name || {Name, _} <- Pairs],
	case length(Names) =:= length(lists:usort(Names)) of
		true -> maps:from_list(Pairs);
		_ -> abortWith("账本里有重复的名字: ~s", [Path])
	end.

toName(_Path, Name) when is_binary(Name) ->
	Name;
toName(_Path, Name) when is_atom(Name) ->
	atom_to_binary(Name, utf8);
toName(_Path, Name) when is_list(Name) ->
	unicode:characters_to_binary(Name);
toName(Path, Name) ->
	abortWith("账本里的名字类型不认识(~p): ~s", [Name, Path]).

toId(_Path, Id) when is_integer(Id) ->
	Id;
toId(Path, Id) ->
	abortWith("账本里的 id 不是整数(~p): ~s", [Id, Path]).

%% @doc 用账本定 id（协议 + 错误码），并把新增条目按模块分段写回账本。
applyLedger(Path, Lg0, SProtoList0, ErrCodeList, MsgModMap, ErrModMap) ->
	MsgIds0 = maps:get(msg, Lg0),
	ErrIds0 = maps:get(err, Lg0),
	SProtoList = assignMsgIds(SProtoList0, MsgIds0, MsgModMap),
	MsgIds = lists:foldl(fun({Name, Id, _, _, _}, Acc) -> maps:put(Name, Id, Acc) end, MsgIds0, SProtoList),
	ErrIds = mergeErrIds(ErrIds0, ErrCodeList),
	MsgMods = mergeMods(MsgModMap, MsgIds),
	ErrMods = mergeMods(ErrModMap, ErrIds),
	checkLedger("协议", MsgIds),
	checkLedger("错误码", ErrIds),
	writeLedger(Path, MsgIds, MsgMods, ErrIds, ErrMods, SProtoList, ErrCodeList),
	reportLedger(Path, Lg0, MsgIds, ErrIds),
	{SProtoList, MsgIds, ErrIds}.

%% @doc 账本里有的沿用旧 id；没有的取「当前最大 id + 1」。
%% 新增条目的发号顺序 = 模块索引(按文件名前缀数字)升序，再按文件内声明顺序，
%% 所以单模块放多少个都不影响顺序；id 本身和模块没有任何关系。
assignMsgIds(SProtoList, MsgIds, MsgModMap) ->
	Sorted = lists:sort(fun(A, B) -> sortKey(A, MsgModMap) =< sortKey(B, MsgModMap) end, SProtoList),
	{NewList, _State} =
		lists:mapfoldl(
			fun({Name, _Seq, FieldList, MsgComment, FieldCmts}, {Map, Next}) ->
				case maps:find(Name, Map) of
					{ok, Id} ->
						{{Name, Id, FieldList, MsgComment, FieldCmts}, {Map, Next}};
					error ->
						{{Name, Next, FieldList, MsgComment, FieldCmts}, {maps:put(Name, Next, Map), Next + 1}}
				end
			end,
			{MsgIds, nextId(MsgIds)},
			Sorted
		),
	NewList.

%% 排序键：模块索引优先，同模块内按解析时的声明顺序。
sortKey({Name, Seq, _FieldList, _MsgComment, _FieldCmts}, MsgModMap) ->
	{modSortKey(maps:get(Name, MsgModMap, ?UnknownMod)), Seq}.

%% @doc 错误码 id 是解析阶段按账本分配的，这里把它们并回账本。
mergeErrIds(ErrIds, ErrCodeList) ->
	lists:foldl(fun({Name, Id, _Desc}, Acc) -> maps:put(Name, Id, Acc) end, ErrIds, ErrCodeList).

%% @doc 段归属：这次构建里出现的以「所在 mpdf 文件」为准；没出现的沿用账本里记的段。
%% @doc 段归属一律按本次构建的文件名现算；这次构建里没出现的条目落 unknown 段。
%% 不从账本继承旧段：协议搬模块后旧值就是错的，而「名字 -> 模块」本次构建本来就有。
mergeMods(BuildMods, Ids) ->
	maps:from_list([{Name, maps:get(Name, BuildMods, ?UnknownMod)} || Name <- maps:keys(Ids)]).

%% @doc 下一个可用 id = 账本里最大 id + 1（删掉的 id 不回收）。
nextId(Map) ->
	lists:max([0 | maps:values(Map)]) + 1.

%% @doc 账本自检：id 唯一且在 1..?MaxMsgId。
checkLedger(Tag, Map) ->
	Ids = maps:values(Map),
	Ok =
		length(Ids) =:= length(lists:usort(Ids))
			andalso lists:all(fun(Id) -> is_integer(Id) andalso Id >= 1 andalso Id =< ?MaxMsgId end, Ids),
	case Ok of
		true ->
			ok;
		_ ->
			abortWith(
				"~s账本校验失败(id 重复或超出 1..~p)。账本里标 unused 的条目也占号，"
				"确实用尽就得改用 4 字节协议号: ~s",
				[Tag, ?MaxMsgId, ledgerPath(".")]
			)
	end.

%% @doc 落盘：两个 term 列表，各自按模块分段（段首 `%% @module 模块名`），
%% 段内按 id 升序。这样给某个模块加协议只会改它那一段，并行开发不同模块不冲突。
writeLedger(Path, MsgIds, MsgMods, ErrIds, ErrMods, SProtoList, ErrCodeList) ->
	MsgUse = maps:from_list([{Name, true} || {Name, _, _, _, _} <- SProtoList]),
	ErrUse = maps:from_list([{Name, true} || {Name, _, _} <- ErrCodeList]),
	Out = [
		u8(
			"%% proto 协议号 / 错误码账本 —— 由 genProto 自动维护，请勿手改\n"
			"%% 两个 term: 协议 [{Name, Id}, ...]  错误码 [{Name, Id}, ...]\n"
			"%% 直接读取: {ok, [MsgIdList, ErrCodeList]} = file:consult(\"msgId.lock\").\n"
			"%% 条目按模块分段排布(段头只是注释)：新协议写在所属模块那一段末尾，\n"
			"%% 所以并行开发不同模块时改的是不同段落，git 不容易冲突。\n"
			"%% 已入账的 id 永远不变；账本里没有的名字取当前最大 id + 1；id 不回收。\n"
			"%% 行尾标 %% unused 的条目本次构建里没出现，但 id 仍然占着。\n"
			"%% 删掉整个文件 = 按模块顺序重新编号(破坏性变更，客户端服务端要一起发)。\n"
		),
		u8("%% ------------------------------ 协议 ------------------------------\n[\n"),
		sectionedBody(MsgIds, MsgMods, MsgUse),
		u8("].\n\n"),
		u8("%% ----------------------------- 错误码 -----------------------------\n[\n"),
		sectionedBody(ErrIds, ErrMods, ErrUse),
		u8("].\n")
	],
	ok = filelib:ensure_dir(Path),
	case file:write_file(Path, unicode:characters_to_binary(Out)) of
		ok -> ok;
		{error, Reason} -> abortWith("写账本失败: ~s (~p)", [Path, Reason])
	end.

%% 一个列表的正文：按模块分段，每段以 `    %% @module X` 开头，段头后面空一行。
sectionedBody(Ids, Mods, InUse) ->
	Groups = groupByModule(Ids, Mods),
	Lines = lists:append([sectionLines(Mod, Pairs, InUse) || {Mod, Pairs} <- Groups]),
	trimLastComma(iolist_to_binary(Lines)).

%% 段头与它下面的条目之间留一个空行，读起来段界清楚。
sectionLines(Mod, Pairs, InUse) ->
	[[<<"    %% @module ">>, Mod, "\n\n"] | [[pairText(Name, Id), ",", unusedMark(Name, InUse), "\n"] || {Name, Id} <- Pairs]].

pairText(Name, Id) ->
	io_lib:format("    {~p, ~p}", [Name, Id]).

unusedMark(Name, InUse) ->
	case maps:is_key(Name, InUse) of
		true -> "";
		_ -> "  %% unused"
	end.

%% @doc 按模块分组（模块按索引升序、段内按 id 升序）。
groupByModule(Ids, Mods) ->
	Entries = [{maps:get(Name, Mods, ?UnknownMod), Id, Name} || {Name, Id} <- maps:to_list(Ids)],
	Sorted = lists:sort(fun({ModA, IdA, _}, {ModB, IdB, _}) -> {modSortKey(ModA), IdA} =< {modSortKey(ModB), IdB} end, Entries),
	Grouped = lists:foldl(
		fun({Mod, Id, Name}, Acc) ->
			case Acc of
				[{Mod, Pairs} | Rest] -> [{Mod, [{Name, Id} | Pairs]} | Rest];
				_ -> [{Mod, [{Name, Id}]} | Acc]
			end
		end,
		[],
		Sorted
	),
	[{Mod, lists:reverse(Pairs)} || {Mod, Pairs} <- lists:reverse(Grouped)].

modSortKey(?UnknownMod) ->
	{2, 0, <<>>};
modSortKey(Mod) when is_list(Mod) ->
	modSortKey(unicode:characters_to_binary(Mod));
modSortKey(Mod) ->
	case binary:split(Mod, <<"_">>) of
		[IdxBin, _] ->
			case string:to_integer(IdxBin) of
				{Index, <<>>} when is_integer(Index) -> {0, Index, Mod};
				_ -> {1, 0, Mod}
			end;
		_ ->
			{1, 0, Mod}
	end.

%% @doc 最后一条后面多了一个逗号（列表不允许尾逗号），去掉它。
trimLastComma(Bin) ->
	case binary:matches(Bin, <<"},">>) of
		[] ->
			Bin;
		Matches ->
			%% Pos 指向 "}"，所以先跳过 2 个字节(} 和 ,)，把逗号去掉再把 } 补回来
			{Pos, _Len} = lists:last(Matches),
			<<Before:Pos/binary, _Skip:2/binary, After/binary>> = Bin,
			<<Before/binary, "}", After/binary>>
	end.

%% @doc 账本有新增条目时打一行提示，方便看出这次构建动了哪些 id。
reportLedger(Path, Lg0, MsgIds, ErrIds) ->
	AddedMsg = [{Name, Id} || {Name, Id} <- maps:to_list(MsgIds), not maps:is_key(Name, maps:get(msg, Lg0))],
	AddedErr = [{Name, Id} || {Name, Id} <- maps:to_list(ErrIds), not maps:is_key(Name, maps:get(err, Lg0))],
	case length(AddedMsg) + length(AddedErr) of
		0 ->
			ok;
		N ->
			say("账本新增 ~p 条(协议 ~p / 错误码 ~p): ~s~n", [N, length(AddedMsg), length(AddedErr), Path])
	end.

%% @doc 账本按协议名记账，所以协议名必须全局唯一。
checkDupMsgName(SProtoList) ->
	Names = [Name || {Name, _, _, _, _} <- SProtoList],
	case length(Names) =:= length(lists:usort(Names)) of
		true ->
			ok;
		_ ->
			Dup = lists:usort(Names -- lists:usort(Names)),
			abortWith("协议名重复（账本按协议名记账，必须全局唯一）: ~s", [joinNames(Dup)])
	end.

joinNames([]) ->
	<<>>;
joinNames([First | Rest]) ->
	iolist_to_binary([First | [[<<", ">>, Name] || Name <- Rest]]).

%% ============================================================================
%% import 声明校验（四语言共用，生成前统一跑一遍）
%% ============================================================================
%% 把「跨模块引用」从隐式（谁引用了谁靠字段反推）改成显式（文件顶部 import X;），
%% 于是下面几类问题都能在生成期报出来，而不是编到一半才发现：
%%   ① import 的模块不存在 / import 自己 / import 成环；
%%   ② 字段用了别家模块的协议却没写 import，或者协议名根本不存在
%%      （以前会静默生成 #Undefined{}，编译期才炸）。
%% 同一 mpdf 内部的互引 / 自引用**不在这里拦**：它们都是合法的协议结构，
%% Erlang 侧靠「模块内拓扑排序 + 环上回边用 _t() 别名」生成，详见 gErlGen:aliasPlan/1。
%% import 不传递：A import B、B import C，A 仍然不能直接用 C 的协议（同 protoc）。

checkImports(ModImports, SProtoList, MsgSecPairs) ->
	Mods = [Sec || {Sec, _} <- ModImports],
	ImpMap = maps:from_list(ModImports),
	%% ① 目标存在 + 不许 import 自己
	lists:foreach(
		fun({Sec, Imps}) ->
			lists:foreach(
				fun(Imp) ->
					case Imp =:= Sec of
						true -> abortWith("~s.mpdf 不能 import 自己", [Sec]);
						_ -> ok
					end,
					case lists:member(Imp, Mods) of
						true -> ok;
						_ -> abortWith("~s.mpdf import 的模块不存在: ~s（可用模块: ~s）", [Sec, Imp, joinNames(Mods)])
					end
				end,
				Imps
			)
		end,
		ModImports
	),
	%% ② import 图不许成环
	lists:foreach(fun(Sec) -> dfsImport(Sec, ImpMap, []) end, Mods),
	Groups = groupMsgsBySec(SProtoList, MsgSecPairs),
	%% ③ 字段类型必须落在「本模块 或 直接 import 的模块」里
	MsgOwner = maps:from_list(MsgSecPairs),
	lists:foreach(
		fun({Sec, Msgs}) ->
			Allowed = [Sec | maps:get(Sec, ImpMap, [])],
			lists:foreach(
				fun({MsgName, _, FieldList, _, _}) ->
					lists:foreach(
						fun({TypeName, FieldName}) -> checkTypeRef(Sec, MsgName, FieldName, TypeName, Allowed, MsgOwner) end,
						msgRefFields(FieldList)
					)
				end,
				Msgs
			)
		end,
		Groups
	).

%% @doc import 依赖图 DFS：Path 是当前这条链，重入说明成环。
dfsImport(Sec, ImpMap, Path) ->
	case lists:member(Sec, Path) of
		true ->
			abortWith("import 出现循环: ~s（import 关系必须是有向无环的）", [joinPath(lists:reverse([Sec | Path]))]);
		_ ->
			lists:foreach(fun(D) -> dfsImport(D, ImpMap, [Sec | Path]) end, maps:get(Sec, ImpMap, []))
	end.

%% @doc 字段类型归属校验：不在任何 mpdf 定义 -> 未定义；在别的模块但没 import -> 提示补 import。
checkTypeRef(Sec, MsgName, FieldName, TypeName, Allowed, MsgOwner) ->
	case maps:find(TypeName, MsgOwner) of
		error ->
			abortWith("~s.mpdf: ~s.~s 的类型 ~s 未定义（不是基础类型，也没有任何 mpdf 定义它）", [Sec, MsgName, FieldName, TypeName]);
		{ok, OwnerSec} ->
			case lists:member(OwnerSec, Allowed) of
				true ->
					ok;
				_ ->
					abortWith(
						"~s.mpdf: ~s.~s 用了 ~s.mpdf 里定义的 ~s，但没有声明 import~n"
						"  在 ~s.mpdf 顶部补一行: import ~s;",
						[Sec, MsgName, FieldName, OwnerSec, TypeName, Sec, OwnerSec]
					)
			end
	end.

%% @doc 把协议按所属模块分段（保持 SProtoList 里的顺序，即协议号序）。
groupMsgsBySec(SProtoList, MsgSecPairs) ->
	Owner = maps:from_list(MsgSecPairs),
	Secs = lists:usort([Sec || {_, Sec} <- MsgSecPairs]),
	[
		{Sec, [M || {Name, _, _, _, _} = M <- SProtoList, maps:get(Name, Owner) =:= Sec]}
		|| Sec <- Secs
	].

%% @doc 一个协议里所有「record 类型字段」及其字段名；oneof 按分支展开，报错能指到分支。
%% list/map 递归取内层类型，基础类型不算引用。
msgRefFields(FieldList) ->
	lists:append([oneFieldRefs(F) || F <- FieldList]).

oneFieldRefs({oneof, _Name, Branches}) when is_list(Branches) ->
	lists:append([[{T, BranchName} || T <- typeRefTypes(BranchType)] || {BranchType, BranchName} <- Branches]);
oneFieldRefs({TypeStr, FieldName}) ->
	[{T, FieldName} || T <- typeRefTypes(TypeStr)];
oneFieldRefs(TypeStr) when is_binary(TypeStr) ->
	[{T, TypeStr} || T <- typeRefTypes(TypeStr)];
oneFieldRefs(_) ->
	[].

typeRefTypes(<<"list[", Rest/binary>>) ->
	[Sub | _] = binary:split(Rest, <<"]">>),
	typeRefTypes(Sub);
typeRefTypes(<<"map<", _/binary>> = MapType) ->
	{KType, VType} = gErlField:parseMapType(MapType),
	typeRefTypes(KType) ++ typeRefTypes(VType);
typeRefTypes(TypeStr) ->
	case gErlField:isBaseType(TypeStr) of
		true -> [];
		_ -> [TypeStr]
	end.

joinPath([]) ->
	<<>>;
joinPath([First | Rest]) ->
	iolist_to_binary([First | [[<<" -> ">>, P] || P <- Rest]]).

%% @doc 源码里的中文必须显式转 UTF-8：二进制字面量里直接写中文会被按低 8 位截断。
u8(Str) ->
	unicode:characters_to_binary(Str).

%% @doc 中文提示一律走 put_chars：io_lib:format 只拼字符不编码，put_chars 才按
%% 设备编码输出。用 ~s 打 UTF-8 二进制会二次编码，打码点列表还会 badarg。
say(Fmt, Args) ->
	io:put_chars(standard_io, io_lib:format(Fmt, Args)).

errorSay(Fmt, Args) ->
	io:put_chars(standard_error, io_lib:format(Fmt, Args)).

%% 中文错误消息末尾统一补换行，免得和 shell 提示粘在一行。
abortWith(Fmt, Args) ->
	errorSay(ensureNl(Fmt), Args),
	halt(1).

ensureNl(Fmt) ->
	Flat = lists:flatten(Fmt),	%% io_lib:format 只吃扁平字符串，不吃 iolist
	case lists:suffix("~n", Flat) of
		true -> Flat;
		_ -> Flat ++ "~n"
	end.

%% @doc 协议所属的模块名（生成 Erl 的 handler 名用；id 不再和模块绑定，反推不出来）。
msgModule(MsgName) ->
	case maps:find(MsgName, erlang:get(pd_msgmod)) of
		{ok, ModName} -> ModName;
		error -> abortWith("找不到协议 ~s 所属的模块", [MsgName])
	end.

%% @doc 协议所属的模块段名（完整模块文件名，如 <<"0_test">>）。生成物按它拆文件，
%% 和账本里 `%% @module` 的段、Erlang 的 handler 模块一一对应。
msgSection(MsgName) ->
	case maps:find(MsgName, erlang:get(pd_msgsec)) of
		{ok, Section} -> Section;
		error -> ?UnknownMod
	end.

%% @doc 段名 -> 生成物里的模块名：pb + 小驼峰，中间的模块索引数字去掉。
%% 0_test -> pbTest、1_error -> pbError、10_x -> pbX、common -> pbCommon。
%% 四种语言的文件名/类名/模块名都用这一套，保证跨语言一眼对得上。
pbModName(Section) ->
	Base = stripIdxPrefix(Section),
	Words = [W || W <- binary:split(Base, <<"_">>, [global]), W =/= <<>>],
	<<"pb", (iolist_to_binary([capitalize(W) || W <- Words]))/binary>>.

stripIdxPrefix(Section) ->
	case binary:split(Section, <<"_">>) of
		[Idx, Rest] ->
			case string:to_integer(Idx) of
				{N, <<>>} when is_integer(N) -> Rest;
				_ -> Section
			end;
		_ ->
			Section
	end.

capitalize(<<C, Rest/binary>>) when C >= $a, C =< $z -> <<(C - 32), Rest/binary>>;
capitalize(Bin) -> Bin.

%% @doc 把协议按模块段分组：段按模块索引的**数字序**（0_test、1_error、10_x），
%% 段内保持入参顺序（调用方传进来的已按 id 升序）。
groupBySection(MsgList) ->
	Grouped = lists:foldl(
		fun({Name, _, _, _, _} = MsgInfo, Acc) ->
			Sec = msgSection(Name),
			maps:update_with(Sec, fun(L) -> [MsgInfo | L] end, [MsgInfo], Acc)
		end,
		#{},
		MsgList
	),
	Secs = lists:sort(fun(A, B) -> modSortKey(A) =< modSortKey(B) end, maps:keys(Grouped)),
	[{Sec, lists:reverse(maps:get(Sec, Grouped))} || Sec <- Secs].

%% ============================================================================
%% 产物头部：内容指纹（以前写的是构建时间）
%% ============================================================================
%% 头部写「构建时间」是不合适的：时间每次都不一样，哪怕协议一个字没改，重新
%% 生成一次也会让所有产物都产生 diff，git 里全是噪声，真正的改动反而看不出来。
%%
%% 现在头部记的是**本文件内容的指纹**：
%%   * 内容不变 -> 指纹不变 -> 整个文件字节完全一致 -> git 里零改动；
%%   * 内容变了 -> 只有真正变了的产物指纹才变，一眼看出动了哪几个文件。
%% 指纹 = 整份内容（占位符原样）的 md5 前 8 位十六进制，纯函数，所以
%% 「同一个 genProto + 同一份 mpdf」永远输出同样的字节，可复现、可进 CI 比对。

-define(FP_MARK, <<"@GENPROTO_FP@">>).

%% @doc 生成一行头部注释，Prefix 为各语言注释符（Erlang `%%`、C#/TS `//`、Lua `--`）。
%% 里面的 @GENPROTO_FP@ 是占位符，落盘前由 writeOut/2 换成本文件的内容指纹。
%% 中文必须 unicode:characters_to_binary/1 显式转 UTF-8——二进制字面量里直接写中文
%% 会按低 8 位截断。
buildStamp(Prefix) ->
	Head = u8(" genProto 自动生成, 请勿手动修改 | 内容指纹 "),
	<<Prefix/binary, Head/binary, (?FP_MARK)/binary, "\n">>.

%% @doc 写产物文件。两步：
%%   1) 把头部占位符填成本文件的内容指纹；
%%   2) 和磁盘上的旧内容逐字节比，一样就**不落盘**（mtime 不变，IDE 和增量
%%      编译不会被无意义地触发）。
%% 返回 ok 表示「已经是目标状态」，不管这次有没有真写。
writeOut(File, Bin0) ->
	Bin = sealFingerprint(Bin0),
	case file:read_file(File) of
		{ok, Bin} ->
			bumpCount(pd_write_unchanged),
			ok;
		_ ->
			case file:write_file(File, Bin) of
				ok ->
					bumpCount(pd_write_written),
					ok;
				{error, Reason} = Err ->
					io:format("[genProto] cannot write ~s: ~p~n", [File, Reason]),
					Err
			end
	end.

%% @doc 把头部占位符替换成本文件内容的指纹（md5 前 8 位十六进制）。
%% 指纹按「占位符原样」的内容算：同内容必得同指纹，不会自己和自己打架。
sealFingerprint(Bin) ->
	case binary:match(Bin, ?FP_MARK) of
		nomatch ->
			Bin;
		_ ->
			<<A:32, _/binary>> = erlang:md5(Bin),
			Fp = iolist_to_binary(io_lib:format("~8.16.0b", [A])),
			binary:replace(Bin, ?FP_MARK, Fp, [global])
	end.

bumpCount(Key) ->
	N = case erlang:get(Key) of
		V when is_integer(V) -> V + 1;
		_ -> 1
	end,
	erlang:put(Key, N),
	N.

%% @doc 打一行汇总：更新了几个、几个没变。没变的那些一个字节都没动。
%% 纯 dump/help 之类没有产物的调用（两个计数都是 0）不打印，免得刷屏。
printWriteSummary() ->
	W = case erlang:get(pd_write_written) of
		V1 when is_integer(V1) -> V1;
		_ -> 0
	end,
	U = case erlang:get(pd_write_unchanged) of
		V2 when is_integer(V2) -> V2;
		_ -> 0
	end,
	case W + U of
		0 -> ok;
		_ -> io:format("~n[genProto] 产物: 更新 ~w 个, 未变 ~w 个（未变的文件不落盘）~n", [W, U])
	end.

%% 如果有其他语言请在这里添加入口函数
genProto([], _SortedSProtoList, _SortedErrList) ->
	ok;
genProto(["help" | _], _SortedSProtoList, _SortedErrList) ->
	printHelp();
genProto(["-h" | _], _SortedSProtoList, _SortedErrList) ->
	printHelp();
genProto(["--help" | _], _SortedSProtoList, _SortedErrList) ->
	printHelp();
genProto(["dump_proto" | LeftArgs], SortedSProtoList, SortedErrList) ->
	io:format("~nSortedSProtoList =~n~p~n~n", [SortedSProtoList]),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto(["dump_ecode" | LeftArgs], SortedSProtoList, SortedErrList) ->
	io:format("~nSortedErrList =~n~p~n~n", [SortedErrList]),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto(["all", AllDir], SortedSProtoList, SortedErrList) ->
	gErlGen:genErl(SortedSProtoList, SortedErrList, AllDir, AllDir),
	gCsGen:genCs(SortedSProtoList, SortedErrList, AllDir, AllDir),
	gLuaGen:genLua(SortedSProtoList, SortedErrList, AllDir, AllDir),
	gTsGen:genTs(SortedSProtoList, SortedErrList, AllDir, AllDir);
genProto(["erl", HrlDir, ErlDir | LeftArgs], SortedSProtoList, SortedErrList) ->
	gErlGen:genErl(SortedSProtoList, SortedErrList, HrlDir, ErlDir),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto(["cs", CsDir | LeftArgs], SortedSProtoList, SortedErrList) ->
	gCsGen:genCs(SortedSProtoList, SortedErrList, CsDir, CsDir),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto(["lua", LuaDir | LeftArgs], SortedSProtoList, SortedErrList) ->
	gLuaGen:genLua(SortedSProtoList, SortedErrList, LuaDir, LuaDir),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
%% Lua 5.1 / LuaJIT 2.1：只把 ByteArray.lua 换成 bit+ffi 版，pb*.lua 一字不差
genProto(["lua51", LuaDir | LeftArgs], SortedSProtoList, SortedErrList) ->
	gLuaGen:genLua51(SortedSProtoList, SortedErrList, LuaDir, LuaDir),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto(["ts", TsDir | LeftArgs], SortedSProtoList, SortedErrList) ->
	gTsGen:genTs(SortedSProtoList, SortedErrList, TsDir, TsDir),
	genProto(LeftArgs, SortedSProtoList, SortedErrList);
genProto([Unknown | _], _SortedSProtoList, _SortedErrList) ->
	io:format("Unknown option: ~s~n~n", [Unknown]),
	printHelp(), halt(1).

