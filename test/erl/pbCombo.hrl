%% genProto 自动生成, 请勿手动修改 | 内容指纹 a0e3614a
-ifndef(__pbCombo_h__).
-define(__pbCombo_h__, true).

-include("pbTest.hrl").

%% 最底层的叶子记录，被 list / map / oneof 到处嵌套引用
-record(comboLeaf, {
	id = 0 :: int32()                                         %% 叶节点编号
	, tag = "" :: string()                                    %% 叶节点标签
}).
%% 中间层节点：单条记录 + 记录列表 + 标量 map 混排
-record(comboNode, {
	head = undefined :: #comboLeaf{}                          %% 头结点
	, leaves = [] :: [#comboLeaf{}]                           %% 子叶列表
	, index = undefined :: undefined | #{string() => int32()} %% 名称 -> 序号
}).
%% 再包一层：记录里套记录，验证多层嵌套的编解码顺序
-record(comboWrap, {
	name = "" :: string()                                     %% 包装名
	, node = undefined :: #comboNode{}                        %% 内层节点
	, rev = undefined :: undefined | #{int32() => string()}   %% 序号 -> 名称（与 node.index 反向）
}).
%% 八种标量键值组合 + 两种 record 值，验证 map 编解码对 key/value 类型都成立
-record(tMapMatrix, {
	s_i = undefined :: undefined | #{string() => int32()}     %% string -> int32
	, i_s = undefined :: undefined | #{int32() => string()}   %% int32 -> string
	, s_s = undefined :: undefined | #{string() => string()}  %% string -> string
	, i_i = undefined :: undefined | #{int32() => int32()}    %% int32 -> int32
	, i64_i = undefined :: undefined | #{int64() => int32()}  %% int64 -> int32
	, u_s = undefined :: undefined | #{uint32() => string()}  %% uint32 -> string
	, s_b = undefined :: undefined | #{string() => binary()}  %% string -> binary
	, i_b = undefined :: undefined | #{int32() => binary()}   %% int32 -> binary
	, s_rec = undefined :: undefined | #{string() => #phoneNumber{}} %% string -> record（0_test 的）
	, i_leaf = undefined :: undefined | #{int32() => #comboLeaf{}} %% int32 -> record（本文件的）
}).
%% 每种元素类型一个字段，含标量 / 字符串 / binary / record
-record(tListMatrix, {
	lb = [] :: [boolean()]                                    %% bool 列表
	, li8 = [] :: [int8()]                                    %% int8 列表
	, lu8 = [] :: [uint8()]                                   %% uint8 列表
	, li16 = [] :: [int16()]                                  %% int16 列表
	, lu16 = [] :: [uint16()]                                 %% uint16 列表
	, li32 = [] :: [int32()]                                  %% int32 列表
	, lu32 = [] :: [uint32()]                                 %% uint32 列表
	, li64 = [] :: [int64()]                                  %% int64 列表
	, lu64 = [] :: [uint64()]                                 %% uint64 列表
	, lint = [] :: [integer()]                                %% 变长整数列表
	, lnum = [] :: [number()]                                 %% number 列表
	, lflt = [] :: [float()]                                  %% 单精度列表
	, ldbl = [] :: [double()]                                 %% 双精度列表
	, lstr = [] :: [string()]                                 %% 字符串列表
	, lbin = [] :: [binary()]                                 %% binary 列表
	, luni = [] :: [#union{}]                                 %% record 列表（0_test 的 union）
	, lph = [] :: [#phoneNumber{}]                            %% record 列表
	, lleaf = [] :: [#comboLeaf{}]                            %% record 列表（本文件的）
	, lnode = [] :: [#comboNode{}]                            %% 列表元素本身是复合记录
	, lli32_1 = [] :: [int32()]                               %% 同类型第 1 组
	, lli32_2 = [] :: [int32()]                               %% 同类型第 2 组
	, lli32_3 = [] :: [int32()]                               %% 同类型第 3 组
	, lmap_1 = undefined :: undefined | #{string() => int32()} %% 同名 map 第 1 组
	, lmap_2 = undefined :: undefined | #{string() => int32()} %% 同名 map 第 2 组
	, lmap_3 = undefined :: undefined | #{string() => int32()} %% 同名 map 第 3 组
}).
%% 9 种分支类型共用一个 oneof，验证 tag 派发和未选中分支不占字节
-record(tOneofMatrix, {
	payload = undefined :: undefined | {flag, boolean()} | {num, int32()} | {text, string()} | {raw, binary()} | {phone, #phoneNumber{}} | {leaf, #comboLeaf{}} | {node, #comboNode{}} | {ids, [int32()]} | {tags, [string()]} %% 载荷：9 个分支里最多一个有效
}).
%% map 值 / record / oneof / 三条同类型列表混在一起，验证深层嵌套的偏移
-record(tNestDeep, {
	ms_leaf = undefined :: undefined | #{string() => #comboLeaf{}} %% string -> 叶记录
	, wrap = undefined :: #comboWrap{}                        %% 三层记录嵌套
	, nested = undefined :: undefined | {as_node, #comboNode{}} | {as_leaf, #comboLeaf{}} %% 嵌套二选一
	, lwrap_1 = [] :: [#comboWrap{}]                          %% 复合记录列表第 1 组
	, lwrap_2 = [] :: [#comboWrap{}]                          %% 复合记录列表第 2 组
	, lwrap_3 = [] :: [#comboWrap{}]                          %% 复合记录列表第 3 组
}).
%% 标量 / 字符串 / map / list / oneof 三轮交替，专门抓「临时变量跨字段复用」
-record(tInterleave, {
	n1 = 0 :: int32()                                         %% 第一轮 int32
	, s1 = "" :: string()                                     %% 第一轮 string
	, m1 = undefined :: undefined | #{string() => int32()}    %% 第一轮 map
	, l1 = [] :: [int32()]                                    %% 第一轮 list
	, o1 = undefined :: undefined | {a, int32()} | {b, string()} %% 第一轮 oneof
	, n2 = 0 :: int32()                                       %% 第二轮 int32
	, s2 = "" :: string()                                     %% 第二轮 string
	, m2 = undefined :: undefined | #{string() => int32()}    %% 第二轮 map
	, l2 = [] :: [int32()]                                    %% 第二轮 list
	, o2 = undefined :: undefined | {a, int32()} | {b, string()} %% 第二轮 oneof（与 o1 分支同名）
	, n3 = 0 :: int32()                                       %% 第三轮 int32
	, s3 = "" :: string()                                     %% 第三轮 string
	, m3 = undefined :: undefined | #{string() => int32()}    %% 第三轮 map
	, l3 = [] :: [int32()]                                    %% 第三轮 list
	, o3 = undefined :: undefined | {a, int32()} | {b, string()} %% 第三轮 oneof
	, b1 = <<>> :: binary()                                   %% binary 第 1 组
	, b2 = <<>> :: binary()                                   %% binary 第 2 组
	, b3 = <<>> :: binary()                                   %% binary 第 3 组
}).
%% 相邻 oneof 中间夹标量，验证 OneofTag 与各分支临时变量在多个 oneof 之间不串
-record(tMultiOneof, {
	a = undefined :: undefined | {x, int32()} | {y, string()} %% 1 号 oneof
	, g1 = 0 :: int32()                                       %% 分隔标量
	, b = undefined :: undefined | {x, int32()} | {y, string()} | {z, binary()} %% 2 号 oneof，多一个 binary 分支
	, g2 = 0 :: int32()                                       %% 分隔标量
	, c = undefined :: undefined | {x, int32()} | {p, #phoneNumber{}} %% 3 号 oneof，含 record 分支
	, g3 = 0 :: int32()                                       %% 分隔标量
	, d = undefined :: undefined | {l, #comboLeaf{}} | {ids, [int32()]} %% 4 号 oneof，含 record 与列表分支
	, g4 = 0 :: int32()                                       %% 分隔标量
	, e = undefined :: undefined | {s, string()} | {x, int32()} %% 5 号 oneof
}).
%% 全部留空时的编码，验证长度前缀写 0 而不是跳过
-record(tEmptyEdge, {
	empty_map = undefined :: undefined | #{string() => int32()} %% 空 map
	, empty_list = [] :: [int32()]                            %% 空 int32 列表
	, empty_strs = [] :: [string()]                           %% 空字符串列表
	, empty_bin = <<>> :: binary()                            %% 空 binary
	, empty_str = "" :: string()                              %% 空字符串
	, none = undefined :: undefined | {x, int32()} | {y, string()} %% 未选中的 oneof
	, empty_phone = undefined :: #phoneNumber{}               %% 全默认值的 record
	, empty_leaf = undefined :: #comboLeaf{}                  %% 全默认值的 record
}).
%% 三组同类型字段挨在一起，验证同名类型的临时变量按组递增
-record(tScalarRun, {
	a1 = 0 :: int32()                                         %% int32 第 1 组
	, a2 = 0 :: int32()                                       %% int32 第 2 组
	, a3 = 0 :: int32()                                       %% int32 第 3 组
	, b1 = "" :: string()                                     %% string 第 1 组
	, b2 = "" :: string()                                     %% string 第 2 组
	, b3 = "" :: string()                                     %% string 第 3 组
	, c1 = undefined :: undefined | #{string() => int32()}    %% map 第 1 组
	, c2 = undefined :: undefined | #{string() => int32()}    %% map 第 2 组
	, c3 = undefined :: undefined | #{string() => int32()}    %% map 第 3 组
}).
%% --- [TEST-VAR] tRepeatAll - 必须放在本文件最后 ------------------------------
%% 同一个协议里每种类型至少出现 3 次（相邻 + 隔开），专门压生成代码的索引计数器：
%% Len1/Len2…、LeftBin3/4…、V1/V2…、MapBin…
%% 下面的分组注释就是这些字段的说明：每组都表示「同一类型重复 N 次」。
-record(tRepeatAll, {
	b1 = false :: boolean()
	, b2 = false :: boolean()
	, b3 = false :: boolean()
	, i32_1 = 0 :: int32()
	, i32_2 = 0 :: int32()
	, i32_3 = 0 :: int32()
	, gap_a = "" :: string()                                  %% 分隔字段
	, i32_4 = 0 :: int32()
	, i8_1 = 0 :: int8()
	, i8_2 = 0 :: int8()
	, u8_1 = 0 :: uint8()
	, i8_3 = 0 :: int8()
	, u8_2 = 0 :: uint8()
	, u8_3 = 0 :: uint8()
	, i16_1 = 0 :: int16()
	, i16_2 = 0 :: int16()
	, i16_3 = 0 :: int16()
	, u16_1 = 0 :: uint16()
	, gap_b = "" :: string()                                  %% 分隔字段
	, u16_2 = 0 :: uint16()
	, u16_3 = 0 :: uint16()
	, i32_5 = 0 :: int32()
	, i32_6 = 0 :: int32()
	, i32_7 = 0 :: int32()
	, u32_1 = 0 :: uint32()
	, u32_2 = 0 :: uint32()
	, u32_3 = 0 :: uint32()
	, i64_1 = 0 :: int64()
	, i64_2 = 0 :: int64()
	, gap_c = "" :: string()                                  %% 分隔字段
	, i64_3 = 0 :: int64()
	, u64_1 = 0 :: uint64()
	, u64_2 = 0 :: uint64()
	, u64_3 = 0 :: uint64()
	, inte_1 = 0 :: integer()
	, inte_2 = 0 :: integer()
	, inte_3 = 0 :: integer()
	, num_1 = 0 :: number()
	, gap_d = "" :: string()                                  %% 分隔字段
	, num_2 = 0 :: number()
	, num_3 = 0 :: number()
	, flt_1 = 0.0 :: float()
	, flt_2 = 0.0 :: float()
	, flt_3 = 0.0 :: float()
	, dbl_1 = 0.0 :: double()
	, dbl_2 = 0.0 :: double()
	, dbl_3 = 0.0 :: double()
	, str_1 = "" :: string()
	, str_2 = "" :: string()
	, str_3 = "" :: string()
	, gap_e = 0 :: int32()                                    %% 分隔字段
	, str_4 = "" :: string()
	, bin_1 = <<>> :: binary()
	, bin_2 = <<>> :: binary()
	, bin_3 = <<>> :: binary()
	, uni_1 = undefined :: #union{}
	, uni_2 = undefined :: #union{}
	, uni_3 = undefined :: #union{}
	, li32_1 = [] :: [int32()]
	, li32_2 = [] :: [int32()]
	, li32_3 = [] :: [int32()]
	, lstr_1 = [] :: [string()]
	, gap_f = 0 :: int32()                                    %% 分隔字段
	, lstr_2 = [] :: [string()]
	, lstr_3 = [] :: [string()]
	, lbin_1 = [] :: [binary()]
	, lbin_2 = [] :: [binary()]
	, lbin_3 = [] :: [binary()]
	, lbool_1 = [] :: [boolean()]
	, lbool_2 = [] :: [boolean()]
	, lbool_3 = [] :: [boolean()]
	, lint_1 = [] :: [integer()]
	, lint_2 = [] :: [integer()]
	, lint_3 = [] :: [integer()]
	, lnum_1 = [] :: [number()]
	, lnum_2 = [] :: [number()]
	, lnum_3 = [] :: [number()]
	, lph_1 = [] :: [#phoneNumber{}]
	, lph_2 = [] :: [#phoneNumber{}]
	, gap_g = "" :: string()                                  %% 分隔字段
	, lph_3 = [] :: [#phoneNumber{}]
	, lleaf_1 = [] :: [#comboLeaf{}]
	, lleaf_2 = [] :: [#comboLeaf{}]
	, lleaf_3 = [] :: [#comboLeaf{}]
	, ms_i_1 = undefined :: undefined | #{string() => int32()}
	, ms_i_2 = undefined :: undefined | #{string() => int32()}
	, ms_i_3 = undefined :: undefined | #{string() => int32()}
	, mi_s_1 = undefined :: undefined | #{int32() => string()}
	, gap_h = 0 :: int32()                                    %% 分隔字段
	, mi_s_2 = undefined :: undefined | #{int32() => string()}
	, mi_s_3 = undefined :: undefined | #{int32() => string()}
	, ms_s_1 = undefined :: undefined | #{string() => string()}
	, ms_s_2 = undefined :: undefined | #{string() => string()}
	, ms_s_3 = undefined :: undefined | #{string() => string()}
	, mi_i_1 = undefined :: undefined | #{int32() => int32()}
	, mi_i_2 = undefined :: undefined | #{int32() => int32()}
	, mi_i_3 = undefined :: undefined | #{int32() => int32()}
	, ms_b_1 = undefined :: undefined | #{string() => binary()}
	, ms_b_2 = undefined :: undefined | #{string() => binary()}
	, ms_b_3 = undefined :: undefined | #{string() => binary()}
	, mi_b_1 = undefined :: undefined | #{int32() => binary()}
	, mi_b_2 = undefined :: undefined | #{int32() => binary()}
	, mi_b_3 = undefined :: undefined | #{int32() => binary()}
	, ms_p_1 = undefined :: undefined | #{string() => #phoneNumber{}}
	, ms_p_2 = undefined :: undefined | #{string() => #phoneNumber{}}
	, ms_p_3 = undefined :: undefined | #{string() => #phoneNumber{}}
	, mi_l_1 = undefined :: undefined | #{int32() => #comboLeaf{}}
	, mi_l_2 = undefined :: undefined | #{int32() => #comboLeaf{}}
	, mi_l_3 = undefined :: undefined | #{int32() => #comboLeaf{}}
	, pick1 = undefined :: undefined | {gold, int32()} | {coupon, string()} | {voucher, binary()} %% 注释pick1
	, gap_i = 0 :: int32()                                    %% 分隔字段
	, pick2 = undefined :: undefined | {gold, int32()} | {coupon, string()} | {phone, #phoneNumber{}} %% 奖励二（与 pick1 分支名重复）
	, gap_j = "" :: string()                                  %% 分隔字段
	, pick3 = undefined :: undefined | {gold, int32()} | {leaf, #comboLeaf{}} | {ids, [int32()]} %% 奖励三
	, ph_1 = undefined :: #phoneNumber{}
	, ph_2 = undefined :: #phoneNumber{}
	, gap_k = "" :: string()                                  %% 分隔字段
	, ph_3 = undefined :: #phoneNumber{}
	, leaf_1 = undefined :: #comboLeaf{}
	, leaf_2 = undefined :: #comboLeaf{}
	, leaf_3 = undefined :: #comboLeaf{}
	, node_1 = undefined :: #comboNode{}
	, node_2 = undefined :: #comboNode{}
	, node_3 = undefined :: #comboNode{}
	, wrap_1 = undefined :: #comboWrap{}
	, wrap_2 = undefined :: #comboWrap{}
	, wrap_3 = undefined :: #comboWrap{}
}).

-endif.
