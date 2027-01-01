-module(codec_test).
-export([run/0, export_vectors/0, verify_cross/0]).

-include("protoMsg.hrl").

run() ->
   ok = round_trip_all(),
   ok = bytes_over16(),
   ok = bytesmap_multi(),
   ok = export_vectors(),
   ok = verify_cross(),
   io:format("codec_test: all ok~n"),
   ok.

%% bytes 的 32 位长度前缀要能突破 string/binary 的 65535 上限（不进 vectors，避免 hex 体积）
bytes_over16() ->
   Big = binary:copy(<<0, 255>>, 35000),          %% 70000 B
   Term = {tbytes, Big, [Big, <<>>]},
   Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
   %% msgId 2 + (4+70000) + listLen 2 + (4+70000) + (4+0)
   Expect = 2 + (4 + 70000) + 2 + (4 + 70000) + 4,
   Expect = byte_size(Bin),
   {testHer, Term} = protoMsg:decode(Bin),
   io:format("  [erl bytes>65535] ~p B round-trip ok~n", [byte_size(Bin)]),
   ok.

round_trip_all() ->
   lists:foreach(
      fun({Name, _MsgId, Term}) ->
         Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
         {testHer, Dec} = protoMsg:decode(Bin),
         true = Dec =:= Term,
         io:format("  [erl round-trip] ~s ok~n", [Name])
      end,
      erl_cases()
   ),
   ok.

erl_cases() ->
   [
      {"phoneNumber_simple", 2,
         {phoneNumber, {test, <<"hello">>}, 100}},
      {"tbinary_basic", 37,
         {tbinary, <<1, 2, 3>>, [<<4, 5>>, <<6>>]}},
      {"tbytes_basic", 60,
         {tbytes, <<1, 2, 3>>, [<<4, 5>>, <<6>>]}},
      {"tbytesmap_basic", 61,
         {tbytesmap, #{<<"k1">> => <<10, 20>>}, 7, {blob, <<30, 40, 50>>}}},
      {"tmap_full", 38,
         {tmap, #{<<"a">> => 1}, #{1 => <<"x">>}, #{}}},
      {"toneof_gold_nil", 39,
         {toneof, 1, {gold, 100}, undefined, <<"hi">>}},
      {"toneof_all_nil", 39,
         {toneof, 0, undefined, undefined, <<>>}}
   ].

export_vectors() ->
   Cases = [vector_case(Name, MsgId, Term) || {Name, MsgId, Term} <- erl_cases()],
   Path = vectors_path("codec_vectors.json"),
   ok = file:write_file(Path, json_doc(Cases)),
   io:format("  [export] ~s (~p cases)~n", [Path, length(Cases)]),
   ok.

vector_case(Name, MsgId, Term) ->
   Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
   <<MsgId:16/big, Body/binary>> = Bin,
   #{
      name => list_to_binary(Name),
      msgId => MsgId,
      msg => atom_to_binary(element(1, Term), utf8),
      full_hex => bin_to_hex(Bin),
      body_hex => bin_to_hex(Body),
      checks => build_checks(Name, Term)
   }.

build_checks("phoneNumber_simple", {phoneNumber, {test, AA}, Type}) ->
   #{
      type => <<"phoneNumber">>,
      fields => #{<<"type">> => Type, <<"number.aa">> => AA}
   };
build_checks("tbinary_basic", {tbinary, Data, Chunks}) ->
   #{
      type => <<"tbinary">>,
      fields => #{
         <<"data.size">> => byte_size(Data),
         <<"chunks.count">> => length(Chunks)
      }
   };
build_checks("tbytes_basic", {tbytes, Data, Chunks}) ->
   #{
      type => <<"tbytes">>,
      fields => #{
         <<"data.size">> => byte_size(Data),
         <<"chunks.count">> => length(Chunks)
      }
   };
build_checks("tbytesmap_basic", {tbytesmap, Blobs, Code, Payload}) ->
   #{
      type => <<"tbytesmap">>,
      fields => #{
         <<"blobs.count">> => maps:size(Blobs),
         <<"blobs.k1.size">> => byte_size(maps:get(<<"k1">>, Blobs, <<>>)),
         <<"code">> => Code,
         <<"payload.tag">> => tbm_tag(Payload),
         <<"payload.size">> => tbm_size(Payload)
      }
   };
build_checks("tmap_full", {tmap, A, N, P}) ->
   #{
      type => <<"tmap">>,
      fields => #{
         <<"attrs.a">> => maps:get(<<"a">>, A, undefined),
         <<"names.1">> => maps:get(1, N, undefined),
         <<"phones.empty">> => maps:size(P) =:= 0
      }
   };
build_checks("toneof_gold_nil", {toneof, Reason, Item, Item2, Tip}) ->
   #{
      type => <<"toneof">>,
      fields => #{
         <<"reason">> => Reason,
         <<"item.tag">> => oneof_tag(Item),
         <<"item2.null">> => Item2 =:= undefined,
         <<"tip">> => Tip
      }
   };
build_checks("toneof_all_nil", {toneof, Reason, Item, Item2, Tip}) ->
   #{
      type => <<"toneof">>,
      fields => #{
         <<"reason">> => Reason,
         <<"item.null">> => Item =:= undefined,
         <<"item2.null">> => Item2 =:= undefined,
         <<"tip">> => Tip
      }
   };
build_checks(_, _) ->
   #{type => <<>>, fields => #{}}.

oneof_tag(undefined) -> 0;
oneof_tag({gold, _}) -> 1;
oneof_tag({coupon, _}) -> 2;
oneof_tag({phone, _}) -> 3.

tbm_tag(undefined) -> 0;
tbm_tag({num, _}) -> 1;
tbm_tag({blob, _}) -> 2.

tbm_size(undefined) -> 0;
tbm_size({num, _}) -> 0;
tbm_size({blob, B}) -> byte_size(B).

%% map<string,bytes> 与 oneof 里的 bytes 分支：覆盖「map 的 K/V 走 encodeValue/decodeValue、
%% oneof 走 buildOneofEncode/Decode」这两条与单字段 / list 不同的代码路径。
%% 不进 vectors：Erlang 按 term order 遍历 map，其他语言按插入序，多元素 map 编出的
%% 字节顺序不同，无法跨语言逐字节比对（tmap_full 只用单元素也是这个原因）。
bytesmap_multi() ->
   Blobs = #{<<"b">> => <<1, 2>>, <<"a">> => <<>>, <<"c">> => <<3, 4, 5, 6>>},
   lists:foreach(
      fun(Payload) ->
         Term = {tbytesmap, Blobs, 7, Payload},
         Bin = iolist_to_binary(protoMsg:encodeBin(Term)),
         {testHer, Dec} = protoMsg:decode(Bin),
         case Dec of
            {tbytesmap, DBlobs, 7, DPayload} ->
               true = DBlobs =:= Blobs,
               true = DPayload =:= Payload,
               ok;
            Other ->
               throw({{bytesmap_multi, Payload}, Other})
         end
      end,
      [{blob, <<9, 8, 7>>}, {num, 42}, undefined]
   ),
   io:format("  [erl bytesmap] map<string,bytes> 3 项 + oneof(num/blob/undef) ok~n"),
   ok.

verify_cross() ->
   Files = filelib:wildcard(filename:join([vectors_dir(), "cross_*.json"])),
   lists:foreach(fun verify_cross_file/1, Files),
   case Files of
      [] ->
         io:format("  [cross erl] no cross_*.json yet (optional)~n");
      _ ->
         io:format("  [cross erl] verified ~p file(s)~n", [length(Files)])
   end,
   ok.

verify_cross_file(Path) ->
   {ok, Text} = file:read_file(Path),
   Name = grab_field_string(Text, <<"name">>),
   Hex = grab_field_string(Text, <<"body_hex">>),
   MsgId = grab_field_int(Text, <<"msgId">>),
   Body = hex_to_bin(Hex),
   {testHer, _Dec} = protoMsg:decodeBin(MsgId, Body),
   io:format("  [cross erl decode] ~s ok~n", [Name]),
   ok.

grab_field_string(Text, Field) ->
   Pat = io_lib:format("\"~ts\": \"([^\"]*)\"", [Field]),
   {match, [Val]} = re:run(Text, Pat, [{capture, all_but_first, binary}]),
   Val.

grab_field_int(Text, Field) ->
   Pat = io_lib:format("\"~ts\": ([0-9]+)", [Field]),
   {match, [Val]} = re:run(Text, Pat, [{capture, all_but_first, binary}]),
   binary_to_integer(Val).

vectors_path(File) ->
   filename:join([vectors_dir(), File]).

vectors_dir() ->
   filename:join([test_root(), "vectors"]).

test_root() ->
   filename:dirname(filename:dirname(code:which(?MODULE))).

%% --- json writer -------------------------------------------------------------

json_doc(Cases) ->
   <<"{", "\n", "  \"version\": 1,", "\n",
     "  \"cases\": ", (json_list(Cases))/binary, "\n",
     "}", "\n">> .

json_list([]) -> <<"[]">>;
json_list(Cases) ->
   Encoded = [json_obj(C) || C <- Cases],
   <<"[", (bin_join(Encoded, <<", ">>))/binary, "]">>.

json_obj(Map) ->
   KVs = maps:to_list(Map),
   Fields = [<<(json_key(K))/binary, ": ", (json_val(V))/binary>> || {K, V} <- KVs],
   <<"{", (bin_join(Fields, <<", ">>))/binary, "}">>.

json_key(K) when is_atom(K) -> json_string(atom_to_binary(K, utf8));
json_key(K) when is_binary(K) -> json_string(K).

json_val(B) when is_binary(B) -> json_string(B);
json_val(I) when is_integer(I) -> integer_to_binary(I);
json_val(true) -> <<"true">>;
json_val(false) -> <<"false">>;
json_val(M) when is_map(M) -> json_obj(M);
json_val(L) when is_list(L) -> json_list(L).

json_string(B) ->
   << $" , (json_escape(B))/binary, $">> .

json_escape(B) ->
   << <<(json_esc(C))/binary>> || <<C>> <= B >>.

json_esc($") -> <<$\\, $">>;
json_esc($\\) -> <<"\\\\">>;
json_esc(C) when C >= 32, C =< 126 -> <<C>>;
json_esc(C) -> unicode:characters_to_binary([C]).

bin_join([H | T], Sep) ->
   bin_join(T, Sep, H).

bin_join([], _, Acc) -> Acc;
bin_join([H | T], Sep, Acc) ->
   bin_join(T, Sep, <<Acc/binary, Sep/binary, H/binary>>).

%% --- hex ---------------------------------------------------------------------

bin_to_hex(Bin) ->
   list_to_binary(
      lists:flatten([[hex_digit(B bsr 4), hex_digit(B band 15)] || <<B>> <= Bin])
   ).

hex_digit(N) when N < 10 -> $0 + N;
hex_digit(N) when N < 16 -> $a + N - 10.

hex_to_bin(Hex) ->
   hex_to_bin(Hex, <<>>).

hex_to_bin(<<>>, Acc) -> Acc;
hex_to_bin(<<C1, C2, Rest/binary>>, Acc) ->
   hex_to_bin(Rest, <<Acc/binary, (hex_val(C1)*16 + hex_val(C2))>>).

hex_val(C) when C >= $0, C =< $9 -> C - $0;
hex_val(C) when C >= $a, C =< $f -> C - $a + 10;
hex_val(C) when C >= $A, C =< $F -> C - $A + 10.
