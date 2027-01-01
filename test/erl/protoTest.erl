%% protoTest：Erlang 侧的全量 round-trip 断言。
%%
%% 和 codec_test 的分工：
%%   codec_test  只跑跨语言共用的 5 条向量（要跟 C#/TS/Lua 对字节、对 json）
%%   protoTest   只跑 Erlang 能表达的边界值：各宽度 min/max、空容器、allType 的
%%               56 个字段全量矩阵、嵌套/同类型多列表、32 位浮点的精确值
%%
%% 用法：erl -noshell -pa . -eval 'protoTest:run(), init:stop().'
%%
%% 两个和编码实现强相关的约定，写用例时必须遵守，否则会误报失败：
%%   1. string 字段 encode 接受 list/binary，decode 一律返回 binary，
%%      所以期望值里字符串必须写成 <<"..">>，写 ".." 一定不相等。
%%   2. float（32 位）和 number 的浮点形态（值 ≤ maxF32 时走 32 位分支）都是
%%      有损的，用例只能用 float32 能精确表示的值（1.5 / -2.25 / 65536.0 …）。
%%      想覆盖 number 的 64 位分支，值要大于 float32 上界，比如 1.0e300。
%%
%% 另外 number 的整数分支只到 int64 范围（min64..max64），拿 uint64 最大值填
%% number 字段会 throw({exceeded_the_integer, V})，所以 unum64 最大只能到 max64。
-module(protoTest).
-export([run/0, export_vectors/0, cross_decode/0]).

-include("protoMsg.hrl").

run() ->
   Cases = cases(),
   lists:foreach(fun run_case/1, Cases),
   ok = export_vectors(),
   io:format("protoTest: ~p cases all ok~n", [length(Cases)]),
   ok.

%% 把 allType 的四条用例（覆盖全部 56 个字段类型）导出成 hex，
%% 让其它三语言的 protoTest 也导出同名文件，再由 compare_proto_vectors 比对字节。
%% 只导出 body（去掉 2 字节 msgId），因为其它语言的 encode 不写协议号。
export_vectors() ->
   Cases = [{Name, Term} || {Name, _MsgId, Term} <- all_type_cases()],
   Items = [io_lib:format("    {\"name\": \"~s\", \"body_hex\": \"~s\"}", [Name, body_hex(Term)])
            || {Name, Term} <- Cases],
   Doc = iolist_to_binary([
      "{\n  \"lang\": \"erl\",\n  \"cases\": [\n",
      lists:join(",\n", Items),
      "\n  ]\n}\n"]),
   Path = vectors_path(<<"proto_erl.json">>),
   ok = file:write_file(Path, Doc),
   io:format("  [export] ~s (~p cases)~n", [Path, length(Cases)]),
   ok.

body_hex(Term) ->
   Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
   <<_MsgId:16/big, Body/binary>> = Bin,
   << <<(hex_digit(B div 16)), (hex_digit(B rem 16))>> || <<B>> <= Body >>.

hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) -> $a + N - 10.

vectors_path(Name) ->
   Beam = code:which(?MODULE),
   Dir = filename:join([filename:dirname(filename:absname(Beam)), "..", "vectors"]),
   ok = filelib:ensure_dir(filename:join(Dir, "x")),
   filename:join(Dir, Name).

%% ============================================================================
%% 断言主体
%% ============================================================================

run_case({Name, MsgId, Term}) ->
   Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
   <<GotId:16/big, _/binary>> = Bin,
   case GotId of
      MsgId ->
         ok;
      _ ->
         fail(Name, {msg_id, MsgId, GotId})
   end,
   {testHer, Dec} = protoMsg:decode(Bin),
   case element(1, Dec) of
      RecName when RecName =:= element(1, Term) ->
         ok;
      Other ->
         fail(Name, {record_name, element(1, Term), Other})
   end,
   case Dec =:= Term of
      true ->
         io:format("  [erl round-trip] ~-24s ~4w B ok~n", [Name, byte_size(Bin)]);
      false ->
         fail(Name, {Term, Dec})
   end.

fail(Name, {msg_id, Want, Got}) ->
   io:format("  [erl round-trip] ~s FAILED: msg id want ~p got ~p~n", [Name, Want, Got]),
   exit({round_trip_failed, Name});
fail(Name, {record_name, Want, Got}) ->
   io:format("  [erl round-trip] ~s FAILED: record want ~p got ~p~n", [Name, Want, Got]),
   exit({round_trip_failed, Name});
fail(Name, {Expected, Actual}) ->
   io:format("  [erl round-trip] ~s FAILED~n"
             "    expected: ~p~n"
             "    actual  : ~p~n", [Name, Expected, Actual]),
   exit({round_trip_failed, Name}).

%% ============================================================================
%% 用例集合
%% ============================================================================

cases() ->
   scalar_cases() ++ list_cases() ++ struct_cases() ++ all_type_cases().

%% --- 标量：每种宽度都取 min/max，验证符号位和位宽没写反 ---------------------
scalar_cases() ->
   [
      {"tbool_true", 6, #tbool{flag = true}},
      {"tbool_false", 6, #tbool{flag = false}},
      {"tint8_minmax", 7, #tint8{int1 = -128, int2 = 127}},
      {"tuint8_minmax", 8, #tuint8{int1 = 0, int2 = 255}},
      {"tint16_minmax", 9, #tint16{int1 = -32768, int2 = 32767}},
      {"tuint16_minmax", 10, #tuint16{int1 = 0, int2 = 65535}},
      %% 10 个同类型字段，值全不同：能抓出「临时变量复用导致串字段」
      {"tint32_10fields", 11, #tint32{
         int1 = -2147483648, int2 = 2147483647, int3 = -1, int4 = 0, int5 = 1,
         int6 = -128, int7 = 127, int8 = 65536, int9 = -65536, int10 = 678665}},
      {"tuint32_minmax", 12, #tuint32{int1 = 0, int2 = 4294967295}},
      {"tint64_minmax", 13, #tint64{int1 = -9223372036854775808, int2 = 9223372036854775807}},
      {"tuint64_minmax", 14, #tuint64{int1 = 0, int2 = 18446744073709551615}},
      %% 变长整数（zigzag），和大端定宽是两套编码：8/16/32/64 四个位宽都走一遍
      {"tinteger_zigzag", 15, #tinteger{
         int1 = -9223372036854775808, int2 = 9223372036854775807, int3 = -1, int4 = 0,
         int5 = 1, int6 = -128, int7 = 127, int8 = 65536}},
      %% number：整数/浮点自适应。float1 走 32 位分支（精确值），float2 超 float32 上界走 64 位
      {"tnumber_both_branch", 16, #tnumber{
         int1 = -9223372036854775808, int2 = 9223372036854775807, int3 = -1, int4 = 0,
         int5 = 1, int6 = 2147483647, int7 = -2147483648, int8 = 128,
         float1 = 1.5, float2 = 1.0e300}},
      {"tfloat_exact", 17, #tfloat{int1 = 1.5, int2 = -2.25}},
      {"tdouble", 18, #tdouble{int1 = 3.141592653589793, int2 = -1.0e300}},
      {"tstring_empty_cjk", 19, #tstring{int1 = <<>>, int2 = <<"这是一个测试"/utf8>>}}
   ].

%% --- 列表：空列表 + 边界元素，验证 16 位长度前缀和元素编码 -------------------
list_cases() ->
   [
      {"tlistbool", 20, #tlistbool{int1 = [true, false, true, false]}},
      {"tlistint8", 21, #tlistint8{int1 = [-128, -1, 0, 127]}},
      {"tlistuint8", 22, #tlistuint8{int1 = [0, 1, 127, 255]}},
      {"tlistint16", 23, #tlistint16{int1 = [-32768, 0, 32767]}},
      {"tlistuint16", 24, #tlistuint16{int1 = [0, 65535]}},
      {"tlistint32_empty", 25, #tlistint32{int1 = []}},
      {"tlistint32_full", 25, #tlistint32{int1 = [-2147483648, -1, 0, 1, 2147483647]}},
      {"tlistuint32", 26, #tlistuint32{int1 = [0, 4294967295]}},
      {"tlistint64", 27, #tlistint64{int1 = [-9223372036854775808, 9223372036854775807]}},
      {"tlistuint64", 28, #tlistuint64{int1 = [0, 18446744073709551615]}},
      {"tlistinteger", 29, #tlistinteger{int1 = [-9223372036854775808, -1, 0, 9223372036854775807]}},
      {"tlistnumber", 30, #tlistnumber{int1 = [-128, 0, 127, 1.5, 1.0e300]}},
      {"tlistfloat", 31, #tlistfloat{int1 = [1.5, -2.25, 65536.0, 0.5]}},
      {"tlistdouble", 32, #tlistdouble{int1 = [3.141592653589793, -1.0e300]}},
      {"tliststring", 33, #tliststring{int1 = [<<>>, <<"abc">>, <<"汉字"/utf8>>]}},
      {"tlistunion", 34, #tlistunion{int1 = [
         #union{test = <<>>, type = 0},
         #union{test = <<"x">>, type = 1}]}}
   ].

%% --- 结构：空 record / 嵌套 / 同类型双列表 / binary / map / oneof ------------
struct_cases() ->
   [
      {"test_one_field", 1, #test{aa = <<"hello">>}},
      {"phoneNumber", 2, #phoneNumber{number = #test{aa = <<"123456789">>}, type = 2}},
      {"person_nested", 3, #person{
         name = <<"Alice">>, id = 10000, email = <<"a@b.c">>,
         phone = [
            #phoneNumber{number = #test{aa = <<"111">>}, type = 1},
            #phoneNumber{number = #test{aa = <<"222">>}, type = 2}]}},
      %% 两个 list[person]：内容故意不同，验证同类型多列表不串值
      {"addressBook_two_lists", 4, #addressBook{
         person = [
            #person{name = <<"Alice">>, id = 1, email = <<>>,
                    phone = [#phoneNumber{number = #test{aa = <<"1">>}, type = 1}]}],
         other = [
            #person{name = <<"Bob">>, id = 2, email = <<"b@b">>, phone = []},
            #person{name = <<"Cid">>, id = 3, email = <<>>, phone = []}]}},
      {"testnull_empty", 36, #testnull{}},
      {"tbinary_empty", 37, #tbinary{data = <<>>, chunks = []}},
      {"tbinary_full", 37, #tbinary{data = <<0, 1, 2, 255>>, chunks = [<<>>, <<"x">>, <<1, 2, 3>>]}},
      %% map 的默认值是 undefined，但 decode 空 map 一定回 #{}, 不是 undefined
      {"tmap_empty", 38, #tmap{attrs = #{}, names = #{}, phones = #{}}},
      {"tmap_full", 38, #tmap{
         attrs = #{<<"a">> => 1, <<"b">> => -1},
         names = #{1 => <<"x">>, -1 => <<"y">>},
         phones = #{<<"p">> => #phoneNumber{number = #test{aa = <<"n">>}, type = 7}}}},
      {"toneof_all_nil", 39, #toneof{reason = 0, item = undefined, item2 = undefined, tip = <<>>}},
      {"toneof_scalar", 39, #toneof{reason = 1, item = {gold, 100}, item2 = undefined, tip = <<"hi">>}},
      {"toneof_string", 39, #toneof{reason = 2, item = undefined, item2 = {coupon, <<"c1">>}, tip = <<>>}},
      {"toneof_record", 39, #toneof{
         reason = 3, item = {phone, #phoneNumber{number = #test{aa = <<"138">>}, type = 2}},
         item2 = undefined, tip = <<"ok">>}}
   ].

%% --- allType：56 个字段一次覆盖全部标量与列表 -------------------------------
%% 三个方向：全默认（每个字段都要占自己的字节，错一个后面整体错位）、
%% 全最小值、全最大值。另外单独一条只改浮点，验证浮点分支不带动别的字段。
all_type_cases() ->
   [
      %% 全默认：注意 string 字段的 record 默认值是 ""（list），decode 回来是 <<>>，
      %% 想让 Term 与 Dec 相等，这两个空串必须显式写成二进制
      {"allType_zero", 35, #allType{string1 = <<>>, string2 = <<>>}},
      {"allType_min", 35, all_type_min()},
      {"allType_max", 35, all_type_max()},
      {"allType_floats", 35, #allType{
         string1 = <<>>, string2 = <<>>,
         f32 = 1.5, f64 = -1.0e300,
         numfloat = 0.1, numdouble = 1.0e300,
         lfloat = [1.5], ldouble = [-1.0e300],
         lnfloat32 = [1.5], lnfloat64 = [-1.0e300]}}
   ].

all_type_min() ->
   #allType{
      flag = false
      , v8 = -128, uv8 = 0, v16 = -32768, uv16 = 0
      , v32 = -2147483648, uv32 = 0
      , v64 = -9223372036854775808, uv64 = 0
      , inte8 = -128, uinte8 = 0, inte16 = -32768, uinte16 = 0
      , inte32 = -2147483648, uinte32 = 0
      , inte64 = -9007199254740991, uinte64 = 0
      , num8 = -128, unum8 = 0, num16 = -32768, unum16 = 0
      , num32 = -2147483648, unum32 = 0
      , num64 = -9007199254740991, unum64 = 0
      , numfloat = 0, numdouble = 0
      , f32 = -1.5, f64 = -1.0e300
      , string1 = <<>>, string2 = <<>>
      , uval = #union{test = <<>>, type = -2147483648}
      , lbool = [false]
      , lint8 = [-128], luint8 = [0]
      , lint16 = [-32768], luint16 = [0]
      , lint32 = [-2147483648], luint32 = [0]
      , lint64 = [-9223372036854775808], luint64 = [0]
      , linte8 = [-128], linte16 = [-32768]
      , linte32 = [-2147483648], linte64 = [-9007199254740991]
      , lnum8 = [-128], lnum16 = [-32768]
      , lnum32 = [-2147483648], lnum64 = [-9007199254740991]
      , lnfloat32 = [-1.5], lnfloat64 = [-1.0e300]
      , lfloat = [-1.5], ldouble = [-1.0e300]
      , lstring = [<<>>]
      , lunion = [#union{test = <<>>, type = 0}]
   }.

all_type_max() ->
   #allType{
      flag = true
      , v8 = 127, uv8 = 255, v16 = 32767, uv16 = 65535
      , v32 = 2147483647, uv32 = 4294967295
      , v64 = 9223372036854775807, uv64 = 9223372036854775807
      , inte8 = 127, uinte8 = 255, inte16 = 32767, uinte16 = 65535
      , inte32 = 2147483647, uinte32 = 4294967295
      , inte64 = 9007199254740991, uinte64 = 9007199254740991
      %% unum64/uinte64 是 number 类型，整数分支上限是 int64 的 max，不能填 uint64 最大值
      , num8 = 127, unum8 = 255, num16 = 32767, unum16 = 65535
      , num32 = 2147483647, unum32 = 4294967295
      , num64 = 9007199254740991, unum64 = 9007199254740991
      , numfloat = 1.5, numdouble = 1.0e300
      , f32 = 1.5, f64 = 1.0e300
      , string1 = <<"this is a test!!!!">>, string2 = <<"这是一个测试"/utf8>>
      , uval = #union{test = <<"u">>, type = 2147483647}
      , lbool = [true, false]
      , lint8 = [127], luint8 = [255]
      , lint16 = [32767], luint16 = [65535]
      , lint32 = [2147483647], luint32 = [4294967295]
      , lint64 = [9223372036854775807], luint64 = [9223372036854775807]
      , linte8 = [127], linte16 = [32767]
      , linte32 = [2147483647], linte64 = [9007199254740991]
      , lnum8 = [127], lnum16 = [32767]
      , lnum32 = [2147483647], lnum64 = [9007199254740991]
      , lnfloat32 = [1.5], lnfloat64 = [1.0e300]
      , lfloat = [1.5], ldouble = [1.0e300]
      , lstring = [<<"abc">>, <<"汉字"/utf8>>]
      , lunion = [#union{test = <<"a">>, type = 1}, #union{test = <<>>, type = 0}]
   }.

%% ============================================================================
%% 跨语言解码：读其它语言编码出的字节，用本语言解码并 dump 出来
%% ============================================================================
%%
%% compare_proto_vectors 只证明「同一份数据，四语言编出的字节一样」。那还不能
%% 推出「A 写的字节 B 能读懂」——字节一样但解码器理解不同，同样会让线上不同端
%% 显示不同的值。所以这里再做一层：每种语言都去解另外三语言编出的字节，把解出来
%% 的数据 dump 成 JSON，再由 compare_xdecode.ts 逐字段对照。
%%
%% dump 里刻意不出现裸 JSON number，否则跨语言没法比：
%%   整数   -> "i:123"            （JS 的 number 只有 2^53，uint64 会失真）
%%   浮点   -> "d:<16 位 hex>"     （double 位模式，避开各语言浮点格式化差异）
%%   字符串 -> "s:..."，bool 用原生 true/false，未设置 -> null
cross_decode() ->
   Dir = vectors_dir(),
   Sources = [{Lang, read_proto_vectors(filename:join(Dir, <<"proto_", Lang/binary, ".json">>))}
              || Lang <- [<<"erl">>, <<"ts">>, <<"cs">>, <<"lua">>],
                 filelib:is_file(filename:join(Dir, <<"proto_", Lang/binary, ".json">>))],
   Cases = [{list_to_binary(Name), MsgId} || {Name, MsgId, _Term} <- all_type_cases()],
   Entries = [cross_entry(Name, MsgId, Sources) || {Name, MsgId} <- Cases],
   Doc = json_encode({obj, [{<<"lang">>, {str, <<"erl">>}},
                            {<<"cases">>, {arr, Entries}}]}),
   Path = filename:join(Dir, <<"xdecode_erl.json">>),
   ok = file:write_file(Path, [Doc, $\n]),
   io:format("  [xdecode] erl <- ~p source(s), ~p cases~n", [length(Sources), length(Cases)]),
   ok.

cross_entry(Name, MsgId, Sources) ->
   Pairs = [{Lang, decode_foreign(MsgId, Hex, Name, Lang)}
            || {Lang, Map} <- Sources, {ok, Hex} <- [maps:find(Name, Map)]],
   {obj, [{<<"name">>, {str, Name}}, {<<"decoded">>, {obj, Pairs}}]}.

%% 解别人的字节，顺手验一遍「解完再编回去必须一字不差」——
%% 这一步能把「解码器漏读某个字段、编码器又刚好没写它」这类互补 bug 拦住。
decode_foreign(MsgId, Hex, CaseName, Lang) ->
   Body = hex_to_bin(Hex),
   {_RecName, Rec} = protoMsg:decodeBin(MsgId, Body),
   <<_Id:16/big, ReBody/binary>> = iolist_to_binary(protoMsg:encodeBin(Rec)),
   case ReBody =:= Body of
      true ->
         ok;
      false ->
         erlang:error({xdecode_reencode_mismatch, CaseName, Lang,
                       byte_size(Body), byte_size(ReBody)})
   end,
   dump_value(Rec).

dump_value(true) -> {raw, <<"true">>};
dump_value(false) -> {raw, <<"false">>};
dump_value(undefined) -> {raw, <<"null">>};
dump_value(V) when is_integer(V) -> {str, <<"i:", (integer_to_binary(V))/binary>>};
%% 浮点按「数学值」判：整数值且能放进 2^53 就写成整数形式。
%% 不能按运行时类型判 —— Erl 里 f32=0.0 是 float，而 TS/C# 解出来只是个 0，
%% 按类型判会让同一份数据在两种语言里 dump 成不同形状。
dump_value(V) when is_float(V) -> dump_float(V);
dump_value(V) when is_binary(V) -> {str, <<"s:", V/binary>>};
dump_value(V) when is_list(V) -> {arr, [dump_value(X) || X <- V]};
dump_value(V) when is_tuple(V) -> record_dump(V).

dump_float(V) ->
   case V == trunc(V) andalso abs(V) =< 9007199254740991 of
      true -> {str, <<"i:", (integer_to_binary(trunc(V)))/binary>>};
      false -> {str, <<"d:", (hexlify(<<V:64/big-float>>))/binary>>}
   end.

record_dump(T) ->
   Name = element(1, T),
   Fields = record_fields(Name),
   Vals = tl(tuple_to_list(T)),
   {obj, lists:sort([{atom_to_binary(F, utf8), dump_value(X)}
                     || {F, X} <- lists:zip(Fields, Vals)])}.

record_fields(allType) -> record_info(fields, allType);
record_fields(union) -> record_info(fields, union).

json_encode({raw, B}) -> B;
json_encode({str, B}) -> [$", escape_json(B), $"];
json_encode({arr, L}) -> [$[, lists:join($,, [json_encode(X) || X <- L]), $]];
json_encode({obj, Pairs}) ->
   [${, lists:join($,, [[json_encode({str, K}), $:, json_encode(V)] || {K, V} <- Pairs]), $}].

escape_json(B) -> << <<(escape_byte(X))/binary>> || <<X>> <= B >>.

escape_byte($") -> <<"\\\"">>;
escape_byte($\\) -> <<"\\\\">>;
escape_byte($\n) -> <<"\\n">>;
escape_byte($\r) -> <<"\\r">>;
escape_byte($\t) -> <<"\\t">>;
escape_byte(X) when X < 32 -> iolist_to_binary(io_lib:format("\\u~4.16.0b", [X]));
escape_byte(X) -> <<X>>.

hexlify(Bin) -> << <<(hex_digit(B div 16)), (hex_digit(B rem 16))>> || <<B>> <= Bin >>.

hex_to_bin(Hex) -> << <<(unhex(A) * 16 + unhex(B))>> || <<A, B>> <= Hex >>.

unhex(C) when C >= $0, C =< $9 -> C - $0;
unhex(C) when C >= $a, C =< $f -> C - $a + 10;
unhex(C) when C >= $A, C =< $F -> C - $A + 10.

%% 各语言导出的 proto_<lang>.json 是同一套骨架，这里只认 name 和 body_hex 两个键
read_proto_vectors(Path) ->
   {ok, Text} = file:read_file(Path),
   {match, Ms} = re:run(Text,
      <<"\"name\"\\s*:\\s*\"([A-Za-z0-9_]+)\"\\s*,\\s*\"body_hex\"\\s*:\\s*\"([0-9a-fA-F]*)\"">>,
      [global, {capture, all_but_first, binary}]),
   maps:from_list([{N, H} || [N, H] <- Ms]).

vectors_dir() ->
   Beam = code:which(?MODULE),
   filename:join([filename:dirname(filename:absname(Beam)), "..", "vectors"]).
