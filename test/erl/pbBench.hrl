%% genProto 自动生成, 请勿手动修改 | 内容指纹 66401f58
-ifndef(__pbBench_h__).
-define(__pbBench_h__, true).

-include("pbCombo.hrl").
-include("pbTest.hrl").

%% 基准测试用的叶子记录：比 comboLeaf 多一个 binary，方便压字节串编解码
-record(benchLeaf, {
	id = 0 :: int32()                                         %% 叶节点编号
	, tag = "" :: string()                                    %% 叶节点标签
	, blob = <<>> :: binary()                                 %% 附加二进制数据
}).
-record(tBenchScalar, {
	a1 = 0 :: int32()                                         %% int32 第 1 个
	, a2 = 0 :: int32()                                       %% int32 第 2 个
	, a3 = 0 :: int32()                                       %% int32 第 3 个
	, a4 = 0 :: int32()                                       %% int32 第 4 个
	, a5 = 0 :: int32()                                       %% int32 第 5 个
	, a6 = 0 :: int32()                                       %% int32 第 6 个
	, a7 = 0 :: int32()                                       %% int32 第 7 个
	, a8 = 0 :: int32()                                       %% int32 第 8 个
	, b1 = 0 :: int64()                                       %% int64 第 1 个
	, b2 = 0 :: int64()                                       %% int64 第 2 个
	, b3 = 0 :: int64()                                       %% int64 第 3 个
	, b4 = 0 :: int64()                                       %% int64 第 4 个
	, s1 = "" :: string()                                     %% 字符串 第 1 个
	, s2 = "" :: string()                                     %% 字符串 第 2 个
	, s3 = "" :: string()                                     %% 字符串 第 3 个
	, s4 = "" :: string()                                     %% 字符串 第 4 个
	, p1 = <<>> :: binary()                                   %% binary 第 1 个
	, p2 = <<>> :: binary()                                   %% binary 第 2 个
	, p3 = <<>> :: binary()                                   %% binary 第 3 个
	, p4 = <<>> :: binary()                                   %% binary 第 4 个
	, f1 = false :: boolean()                                 %% 布尔第 1 个
	, f2 = false :: boolean()                                 %% 布尔第 2 个
	, f3 = 0.0 :: float()                                     %% 单精度
	, f4 = 0.0 :: double()                                    %% 双精度
}).
-record(tBenchList, {
	scores = [] :: [int32()]                                  %% 大 int32 列表
	, labels = [] :: [string()]                               %% 字符串列表
	, chunks = [] :: [binary()]                               %% binary 列表
	, items = [] :: [#benchLeaf{}]                            %% 记录列表（本文件的叶子）
	, extras = [] :: [#comboLeaf{}]                           %% 记录列表（2_combo 的叶子）
}).
-record(tBenchMap, {
	attrs = undefined :: undefined | #{string() => int32()}   %% string -> int32
	, rev = undefined :: undefined | #{int32() => string()}   %% int32 -> string
	, lookup = undefined :: undefined | #{string() => #benchLeaf{}} %% string -> 记录
	, phones = undefined :: undefined | #{string() => #phoneNumber{}} %% string -> 记录（0_test 的）
	, tags = undefined :: undefined | #{string() => string()} %% string -> string
}).
-record(tBenchOneof, {
	seq = 0 :: int32()                                        %% 序号，固定字段
	, reward = undefined :: undefined | {gold, int32()} | {coupon, string()} | {leaf, #benchLeaf{}} | {phone, #phoneNumber{}} %% 奖励
	, meta = undefined :: undefined | {code, int32()} | {note, string()} %% 元信息
	, payload = undefined :: undefined | {raw, binary()} | {text, string()} | {blob, #benchLeaf{}} %% 载荷
	, tip = "" :: string()                                    %% 提示语，验证 oneof 之后的字段偏移
}).
-record(tBenchNested, {
	root = undefined :: #benchLeaf{}                          %% 单条记录
	, contact = undefined :: #phoneNumber{}                   %% 另一模块的单条记录
	, leaf = undefined :: #comboLeaf{}                        %% 第三模块的单条记录
	, children = [] :: [#benchLeaf{}]                         %% 记录列表
	, contacts = [] :: [#phoneNumber{}]                       %% 记录列表
}).
%% 所有类别混在一个协议里，是基准测试的主载荷
-record(tBenchHeavy, {
	seq = 0 :: int32()                                        %% 序号
	, title = "" :: string()                                  %% 标题
	, root = undefined :: #benchLeaf{}                        %% 单条记录
	, items = [] :: [#benchLeaf{}]                            %% 记录列表
	, scores = [] :: [int32()]                                %% 标量列表
	, labels = [] :: [string()]                               %% 字符串列表
	, chunks = [] :: [binary()]                               %% binary 列表
	, attrs = undefined :: undefined | #{string() => int32()} %% string -> int32
	, rev = undefined :: undefined | #{int32() => string()}   %% int32 -> string
	, lookup = undefined :: undefined | #{string() => #benchLeaf{}} %% string -> 记录
	, phones = undefined :: undefined | #{string() => #phoneNumber{}} %% string -> 记录
	, reward = undefined :: undefined | {gold, int32()} | {coupon, string()} | {leaf, #benchLeaf{}} | {phone, #phoneNumber{}} %% 奖励
	, meta = undefined :: undefined | {code, int32()} | {note, string()} %% 元信息
	, payload = <<>> :: binary()                              %% 大块二进制
	, extras = [] :: [#comboLeaf{}]                           %% 记录列表（2_combo 的叶子）
}).

-endif.
