-module(gLuaGen).

-export([
   genLua/4
   , genLua51/4
]).

%% 一条消息 = 一个 do...end 块：内部用 local，块结束后寄存器可以复用
%% （Lua 单函数最多 200 个 local，全文件 3000+ 条消息只有靠作用域才能过）。
%% 跨消息引用（decode 里的 person()）在运行时按全局名查找，由入口注入。
spellMsgBlock({MsgName, MsgId, FieldList, MsgComment, FieldCmts}) ->
   Member = iolist_to_binary(gComment:trail(
      [gLuaField:builtMemberStr(T) || T <- FieldList], FieldList, FieldCmts, <<"--">>)),
   Doc = gComment:luaDoc(MsgComment),
   Encode = <<<<(gLuaField:builtEncodeStr(T))/binary>> || T <- FieldList>>,
   Decode = <<<<(gLuaField:builtDecodeStr(T))/binary>> || T <- FieldList>>,
   %% smGoods 是奖励/掉落列表元素，业务代码沿用老字段名 typeId
   %% （CommonGoodsListVo.pro_list 里就叫 typeId），而协议字段是 type_id。
   %% 给这一个结构加只读别名，否则全客户端上百处 vo.typeId 全是 nil。
   %% 其它消息保持 __index = _mt（查表，零额外开销）。
   IndexDef =
      case MsgName of
         <<"smGoods">> ->
            <<MsgName/binary, "_mt.__index = function(t, k)\n",
              "\tif k == \"typeId\" then return rawget(t, \"type_id\") end\n",
              "\treturn ", MsgName/binary, "_mt[k]\n",
              "end\n\n">>;
         _ ->
            <<MsgName/binary, "_mt.__index = ", MsgName/binary, "_mt\n\n">>
      end,
   <<"do\n",
     "local ", MsgName/binary, "_mt = {}\n",
     IndexDef/binary,
     Doc/binary,
     "local function ", MsgName/binary, "()\n",
     "\treturn setmetatable({\n",
     "\t\tmsgId = ", (integer_to_binary(MsgId))/binary, ",\n",
     Member/binary,
     "\t}, ", MsgName/binary, "_mt)\n",
     "end\n\n",
     "function ", MsgName/binary, "_mt:encode(byteArray)\n",
     Encode/binary,
     "\treturn byteArray\n",
     "end\n\n",
     "function ", MsgName/binary, "_mt:decode(byteArray)\n",
     Decode/binary,
     "end\n\n",
     "function ", MsgName/binary, "_mt:build(byteArray)\n",
     "\tbyteArray.reset()\n",
     "\tbyteArray.write_uint16(", (integer_to_binary(MsgId))/binary, ")\n",
     "\tself:encode(byteArray)\n",
     "\treturn byteArray.getBytes()\n",
     "end\n\n",
     "M.", MsgName/binary, " = ", MsgName/binary, "\n",
     "M.", MsgName/binary, "_mt = ", MsgName/binary, "_mt\n",
     "end\n\n">>.

spellMsgName(MsgId, MsgName) ->
   <<"\t[", (integer_to_binary(MsgId))/binary, "] = \"", MsgName/binary, "\",\n">>.

%% 每个模块一个文件：pb<模块>.lua，返回本模块的 {构造函数, 元表} 表
writeMsgModule(LuaDir, Section, MsgList) ->
   ModName = genProto:pbModName(Section),
   Body = <<<<(spellMsgBlock(Msg))/binary>> || Msg <- MsgList>>,
   Bin = unicode:characters_to_binary([
           "-- 模块 ", Section, " -> ", ModName, "：本文件由 genProto 按 mpdf 模块拆分生成\n",
           "local M = {}\n\n",
           Body,
           "return M\n"]),
   do_write_lua(LuaDir, ModName, Bin).

%% 入口：外部只加载这一个文件。合并各模块，并注入全局以兼容老代码的 test() 调用
%%
%% 另外生成 5 个统一入口，让客户端和 Erlang 侧的 protoMsg 接口对称：
%%   protoMsg.new(msgId) / newByName(name) / decode(msgId, ba) / encode(obj) / parse(bytes)
%% msgId -> 类名 的分发表不在本文件生成，直接复用 protoName.lua（生成器产出全量映射），
%% 避免同一份数据在两处各存一遍、补协议时漂移。
writeEntry(LuaDir, Sections) ->
   Ns = luaNs(),
   ModuleLines = <<<<"\t\"", Ns/binary, (genProto:pbModName(Section))/binary, "\",\n">> || Section <- Sections>>,
   Bin = unicode:characters_to_binary([
           "-- 协议编解码入口（唯一对外入口）。各模块实现在 pb<模块>.lua\n",
           "--\n"
           "-- 注意：本工程全局 require 被 LuaMemManager 重载过，对 game.* 走懒加载分支时**只登记\n"
           "-- 进 class_list，不加载模块、也不返回模块本体**。这里的子模块返回值要立刻合并，所以必须\n"
           "-- 显式走原始 require（对应 gLuaGen:writeEntry 的同名改动）。\n"
           "local require = _G.originalRequire or _G.require\n\n"
           "local protoMsg = {}\n\n"
           "local modules = {\n",
           ModuleLines,
           "}\n\n"
           "for _, name in ipairs(modules) do\n"
           "\tlocal m = require(name)\n"
           "\tfor k, v in pairs(m) do\n"
           "\t\tprotoMsg[k] = v\n"
           "\t\t_G[k] = v -- 兼容：老代码直接调用全局 x()\n"
           "\tend\n"
           "end\n\n",
           "-- msgId -> 消息类名：复用 protoName.lua（生成器产出的全量映射）\n"
           "local byId = require(\"", Ns, "protoName\")\n"
           "protoMsg.byId = byId\n\n",
           "-- ByteArray 构造器由同目录 ByteArray.lua 注入全局，这里只保证它被加载\n"
           "require(\"", Ns, "ByteArray\")\n\n",
           "--- 按 msgId 新建空消息；msgId 未定义时返回 nil（调用方必须判空）\n"
           "function protoMsg.new(msgId)\n"
           "\tlocal name = byId[msgId]\n"
           "\tif name == nil then return nil end\n"
           "\treturn protoMsg[name]()\n"
           "end\n\n",
           "--- 按消息类名新建\n"
           "function protoMsg.newByName(name)\n"
           "\tlocal ctor = protoMsg[name]\n"
           "\tif type(ctor) ~= \"function\" then return nil end\n"
           "\treturn ctor()\n"
           "end\n\n",
           "--- 按 msgId 解析消息体：msgId 已被读掉，byteArray 指向 body 起点\n"
           "function protoMsg.decode(msgId, byteArray)\n"
           "\tlocal obj = protoMsg.new(msgId)\n"
           "\tif obj == nil then return nil end\n"
           "\tobj:decode(byteArray)\n"
           "\treturn obj\n"
           "end\n\n",
           "--- 组包：返回 <<msgId:16, body>>，不含长度头（长度头按帧格式由网络层补）\n"
           "function protoMsg.encode(obj)\n"
           "\treturn obj:build(ByteArray())\n"
           "end\n\n",
           "--- 整帧解析：bytes 以 2 字节 msgId 开头，返回 (实例, msgId)\n"
           "function protoMsg.parse(bytes)\n"
           "\tlocal ba = ByteArray()\n"
           "\tba.setBytes(bytes)\n"
           "\tlocal msgId = ba.read_uint16()\n"
           "\treturn protoMsg.decode(msgId, ba), msgId\n"
           "end\n\n",
           "return protoMsg\n"]),
   do_write_lua(LuaDir, <<"protoMsg">>, Bin).

%% Lua 侧模块命名空间：genProto.bat 通过环境变量 GENPROTO_LUA_NS 传入（如 "game.proto."），
%% 让 require("game.proto.pbBattle") 命中客户端 Lua/game/proto/pbBattle.lua。
%% 未设置时退化为裸模块名（产物与上游默认用法完全一致）。
luaNs() ->
   case os:getenv("GENPROTO_LUA_NS") of
      false -> <<>>;
      S -> unicode:characters_to_binary(S)
   end.

%% 两个 target 只差 ByteArray.lua 一个文件：生成的 pb*.lua 调用的是 byteArray 的
%% 方法名（write_uint8 / read_string / ...），两种实现的方法名和字节语义完全一致，
%% 所以 pb*.lua 两侧逐字节相同，跨语言向量比对不用分叉。
genLua(SortedSProtoList, SortedErrList, LuaDir, OutDir) ->
   genLua(SortedSProtoList, SortedErrList, LuaDir, OutDir, lua53).

genLua51(SortedSProtoList, SortedErrList, LuaDir, OutDir) ->
   genLua(SortedSProtoList, SortedErrList, LuaDir, OutDir, lua51).

genLua(SortedSProtoList, _SortedErrList, LuaDir, _, Target) ->
   ok = ensure_out_dir(LuaDir),
   ok = write_byte_array(LuaDir, Target),

   %% 按 mpdf 模块拆文件：一个模块一个 lua，入口只负责 require
   Groups = genProto:groupBySection(SortedSProtoList),
   SecFiles = [writeMsgModule(LuaDir, Section, MsgList) || {Section, MsgList} <- Groups],
   EntryFile = writeEntry(LuaDir, [Section || {Section, _} <- Groups]),

   %% msgId -> 消息名，全量一条不落。protoMsg.lua 的 byId 直接复用这张表
   MsgNameBody = <<<<(spellMsgName(MsgId, MsgName))/binary>> || {MsgName, MsgId, _, _, _} <- SortedSProtoList>>,
   MsgNameFile = do_write_lua(LuaDir, <<"protoName">>, unicode:characters_to_binary([
                    "-- msgId -> 消息名（由 mpdf 生成）。protoMsg.lua 的 byId 复用这张表，勿另建\n",
                    "ProtoMsgName =\n{\n", MsgNameBody, "}\n\n",
                    "return ProtoMsgName\n"])),

   io:format("protoConvert lua dir : ~s ~n", [LuaDir]),
   io:format("protoConvert to lua file ~s (entry) succ.~n", [EntryFile]),
   [io:format("protoConvert to lua file ~s succ.~n", [F]) || F <- SecFiles ++ [MsgNameFile]],
   ok.

%% 写 lua 失败必须炸出来：以前只打一行 "write to lua file error"，后面照样
%% 打印 succ.，调用方以为生成成功、其实一个文件都没写（输出目录不存在就是这样）。
do_write_lua(OutDir, NameBin, BinStr) ->
   Filename = filename:join(OutDir, unicode:characters_to_list(<<NameBin/binary, ".lua">>)),
   case filelib:ensure_dir(Filename) of
      ok ->
         ok;
      {error, MkReason} ->
         abort("[genProto] cannot create lua dir for ~s: ~p", [Filename, MkReason])
   end,
   case genProto:writeOut(Filename, <<(genProto:buildStamp(<<"--">>))/binary, BinStr/binary>>) of
      ok ->
         ok;
      {error, Reason} ->
         abort("[genProto] cannot write ~s: ~p", [Filename, Reason])
   end,
   Filename.

%% ByteArray 的模板随 target 换，头部写清「运行时基线 + target」，
%% 产物本身就能看出来是给哪个运行时的（生成标记）。
byte_array_spec(lua53) ->
   {<<"gLuaCode.lua">>, <<"Lua 5.3+ (string.pack)">>};
byte_array_spec(lua51) ->
   {<<"gLuaCode51.lua">>, <<"Lua 5.1 / LuaJIT 2.1 (bit + ffi)">>}.

write_byte_array(LuaDir, Target) ->
   {TplName, Baseline} = byte_array_spec(Target),
   Template = byte_array_template_path(TplName),
   case file:read_file(Template) of
      {ok, Bin} ->
         Dst = filename:join([LuaDir, "ByteArray.lua"]),
         %% 中文必须走 unicode:characters_to_binary：二进制字面量里直接写中文
         %% 会被按低 8 位截断（头部会变成乱码）
         Head = unicode:characters_to_binary([
            genProto:buildStamp(<<"--">>),
            "-- 运行时基线: ", Baseline, " | target=", atom_to_binary(Target, utf8), "\n"]),
         case genProto:writeOut(Dst, <<Head/binary, Bin/binary>>) of
            ok ->
               ok;
            {error, Reason} ->
               abort("[genProto] cannot write ~s: ~p", [Dst, Reason])
         end;
      {error, Reason} ->
         %% 没有 ByteArray.lua，生成的 pb*.lua 全是废的（encode/decode 都调它），
         %% 所以这里直接中止，别让「缺模板」混成一条 warning 被忽略。
         abort("[genProto] cannot read lua template ~s: ~p", [Template, Reason])
   end.

%% 模板路径：仓库布局不固定（仓库根、<root>/test、_build/default/bin、生产上的
%% yzyTools\genProto 都有），所以不写死某一种，而是：
%%   1) GENPROTO_LUA_TEMPLATE 指定的路径最优先；
%%   2) escript 所在目录及其兄弟目录里的 genProto / genProtos（生产布局）；
%%   3) escript 目录、当前工作目录各自向上 6 层，找 <任意层>/src/writeLua/。
%% 模板文件在 src/writeLua（gLuaCode.lua = 5.3 版，gLuaCode51.lua = 5.1 版）。
byte_array_template_path(TplName) ->
   Tpl = unicode:characters_to_list(TplName),
   Candidates = template_candidates(Tpl),
   case [P || P <- Candidates, filelib:is_file(P)] of
      [Found | _] ->
         Found;
      [] ->
         abort(
            "[genProto] lua template ~s not found. Tried:~n~s"
            "  fix: put it at one of the paths above, or set GENPROTO_LUA_TEMPLATE=<path>~n",
            [Tpl, [["    ", P, "\n"] || P <- Candidates]]
         )
   end.

template_candidates(Tpl) ->
   ScriptDir = filename:dirname(filename:absname(escript:script_name())),
   FromEnv =
      case os:getenv("GENPROTO_LUA_TEMPLATE") of
         false -> [];
         "" -> [];
         Env -> [Env]
      end,
   Sibling = [
      filename:join([ScriptDir, "genProtos", "src", "writeLua", Tpl]),
      filename:join([ScriptDir, "genProto", "src", "writeLua", Tpl]),
      filename:join([ScriptDir, "..", "genProtos", "src", "writeLua", Tpl]),
      filename:join([ScriptDir, "..", "genProto", "src", "writeLua", Tpl])
   ],
   FromEnv ++ uniq(Sibling ++ [filename:join([Root, "src", "writeLua", Tpl]) || Root <- search_roots()]).

%% 查找起点：escript 目录、当前工作目录，各自向上最多 6 层（到盘符为止）。
search_roots() ->
   ScriptDir = filename:dirname(filename:absname(escript:script_name())),
   Cwd =
      case file:get_cwd() of
         {ok, Dir} ->
            filename:absname(Dir);
         _ ->
            ScriptDir
      end,
   uniq(ancestors(ScriptDir, 6) ++ ancestors(Cwd, 6)).

ancestors(Dir, Depth) ->
   Parent = filename:dirname(Dir),
   case Depth =< 0 orelse Parent =:= Dir of
      true ->
         [Dir];
      _ ->
         [Dir | ancestors(Parent, Depth - 1)]
   end.

uniq(List) ->
   uniq(List, #{}, []).

uniq([], _Seen, Acc) ->
   lists:reverse(Acc);
uniq([H | T], Seen, Acc) ->
   case maps:is_key(H, Seen) of
      true ->
         uniq(T, Seen, Acc);
      _ ->
         uniq(T, Seen#{H => 1}, [H | Acc])
   end.

ensure_out_dir(Dir) ->
   case filelib:ensure_dir(filename:join(Dir, ".keep")) of
      ok ->
         ok;
      {error, Reason} ->
         abort("[genProto] cannot create lua output dir ~s: ~p", [Dir, Reason])
   end.

abort(Fmt, Args) ->
   io:format(standard_error, "~s~n", [lists:flatten(io_lib:format(Fmt, Args))]),
   halt(1).
