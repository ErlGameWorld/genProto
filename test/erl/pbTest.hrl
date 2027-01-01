%% genProto 自动生成, 请勿手动修改 | 内容指纹 a23c4c90
-ifndef(__pbTest_h__).
-define(__pbTest_h__, true).


%% 测试协议 注释可以用 %% 也可以用 //
-record(test, {
	aa = "" :: string()                                       %% 唯一字段：验证只有一个成员的最小协议
}).
%% phoneNumber info
%% 被 person / tmap / toneof 反复引用的叶子记录，是「嵌套 record」的最小样例
-record(phoneNumber, {
	number = undefined :: #test{}                             %% 电话号码
	, type = 0 :: int32()                                     %% 类型
}).
%% person info
%% 注释 tttttt33 辅导费
%% 1111 tttttt33 辅导费
-record(person, {
	name = "" :: string()                                     %% 名字
	, id = 0 :: int32()                                       %% 错误码 其他注释辅导费
	, email = "" :: string()                                  %% fdfd tttttt33 辅导费
	, phone = [] :: [#phoneNumber{}]                          %% list of phoneNumber
}).
%% addressBook info
%% 两个 list[person]：验证 record 列表，以及同类型多列表不串值
-record(addressBook, {
	person = [] :: [#person{}]                                %% 人员列表
	, other = [] :: [#person{}]                               %% 第二个人员列表（内容与上一字段独立）
}).
%% 被 allType / tlistunion 复用的普通记录，字段故意做成「一复杂一简单」
-record(union, {
	test = "" :: string()                                     %% 字符串载荷
	, type = 0 :: int32()                                     %% 类型标记，配合 test 判断载荷怎么解释
}).
%% 布尔标量
-record(tbool, {
	flag = false :: boolean()                                 %% 真 / 假
}).
%% int8（有符号 1 字节）
-record(tint8, {
	int1 = 0 :: int8()                                        %% int8 值1
	, int2 = 0 :: int8()                                      %% int8 值2（验证同类型多字段互不影响）
}).
%% uint8（无符号 1 字节）
-record(tuint8, {
	int1 = 0 :: uint8()                                       %% uint8 值1
	, int2 = 0 :: uint8()                                     %% uint8 值2
}).
%% int16（有符号 2 字节，大端）
-record(tint16, {
	int1 = 0 :: int16()                                       %% int16 值1
	, int2 = 0 :: int16()                                     %% int16 值2
}).
%% uint16（无符号 2 字节，大端）
-record(tuint16, {
	int1 = 0 :: uint16()                                      %% uint16 值1
	, int2 = 0 :: uint16()                                    %% uint16 值2
}).
%% int32 ×10：连续同类型字段，验证临时变量按字段递增而不是复用
-record(tint32, {
	int1 = 0 :: int32()                                       %% int32 值1
	, int2 = 0 :: int32()                                     %% int32 值2
	, int3 = 0 :: int32()                                     %% int32 值3
	, int4 = 0 :: int32()                                     %% int32 值4
	, int5 = 0 :: int32()                                     %% int32 值5
	, int6 = 0 :: int32()                                     %% int32 值6
	, int7 = 0 :: int32()                                     %% int32 值7
	, int8 = 0 :: int32()                                     %% int32 值8
	, int9 = 0 :: int32()                                     %% int32 值9
	, int10 = 0 :: int32()                                    %% int32 值10
}).
%% uint32（无符号 4 字节）
-record(tuint32, {
	int1 = 0 :: uint32()                                      %% uint32 值1
	, int2 = 0 :: uint32()                                    %% uint32 值2
}).
%% int64（有符号 8 字节）
-record(tint64, {
	int1 = 0 :: int64()                                       %% int64 值1
	, int2 = 0 :: int64()                                     %% int64 值2
}).
%% uint64（无符号 8 字节）
-record(tuint64, {
	int1 = 0 :: uint64()                                      %% uint64 值1
	, int2 = 0 :: uint64()                                    %% uint64 值2
}).
%% integer ×8：变长整数（zigzag），和大端定宽的 intN 是两套编码
-record(tinteger, {
	int1 = 0 :: integer()                                     %% 变长整数 值1
	, int2 = 0 :: integer()                                   %% 变长整数 值2
	, int3 = 0 :: integer()                                   %% 变长整数 值3
	, int4 = 0 :: integer()                                   %% 变长整数 值4
	, int5 = 0 :: integer()                                   %% 变长整数 值5
	, int6 = 0 :: integer()                                   %% 变长整数 值6
	, int7 = 0 :: integer()                                   %% 变长整数 值7
	, int8 = 0 :: integer()                                   %% 变长整数 值8
}).
%% number ×10：数值类型，整数/浮点自适应，和 integer 的区别在浮点也能装
-record(tnumber, {
	int1 = 0 :: number()                                      %% number 值1
	, int2 = 0 :: number()                                    %% number 值2
	, int3 = 0 :: number()                                    %% number 值3
	, int4 = 0 :: number()                                    %% number 值4
	, int5 = 0 :: number()                                    %% number 值5
	, int6 = 0 :: number()                                    %% number 值6
	, int7 = 0 :: number()                                    %% number 值7
	, int8 = 0 :: number()                                    %% number 值8
	, float1 = 0 :: number()                                  %% number 里存的浮点值1
	, float2 = 0 :: number()                                  %% number 里存的浮点值2
}).
%% float（4 字节单精度）
-record(tfloat, {
	int1 = 0.0 :: float()                                     %% 单精度 值1
	, int2 = 0.0 :: float()                                   %% 单精度 值2
}).
%% double（8 字节双精度）
-record(tdouble, {
	int1 = 0.0 :: double()                                    %% 双精度 值1
	, int2 = 0.0 :: double()                                  %% 双精度 值2
}).
%% string：2 字节长度前缀 + UTF-8 字节，空串和非空都要能往返
-record(tstring, {
	int1 = "" :: string()                                     %% 字符串 值1
	, int2 = "" :: string()                                   %% 字符串 值2
}).
%% list[bool]
-record(tlistbool, {
	int1 = [] :: [boolean()]                                  %% 布尔列表
}).
%% list[int8]
-record(tlistint8, {
	int1 = [] :: [int8()]                                     %% int8 列表
}).
%% list[uint8]
-record(tlistuint8, {
	int1 = [] :: [uint8()]                                    %% uint8 列表
}).
%% list[int16]
-record(tlistint16, {
	int1 = [] :: [int16()]                                    %% int16 列表
}).
%% list[uint16]
-record(tlistuint16, {
	int1 = [] :: [uint16()]                                   %% uint16 列表
}).
%% list[int32]
-record(tlistint32, {
	int1 = [] :: [int32()]                                    %% int32 列表
}).
%% list[uint32]
-record(tlistuint32, {
	int1 = [] :: [uint32()]                                   %% uint32 列表
}).
%% list[int64]
-record(tlistint64, {
	int1 = [] :: [int64()]                                    %% int64 列表
}).
%% list[uint64]
-record(tlistuint64, {
	int1 = [] :: [uint64()]                                   %% uint64 列表
}).
%% list[integer]
-record(tlistinteger, {
	int1 = [] :: [integer()]                                  %% 变长整数列表
}).
%% list[number]
-record(tlistnumber, {
	int1 = [] :: [number()]                                   %% number 列表
}).
%% list[float]
-record(tlistfloat, {
	int1 = [] :: [float()]                                    %% 单精度列表
}).
%% list[double]
-record(tlistdouble, {
	int1 = [] :: [double()]                                   %% 双精度列表
}).
%% list[string]
-record(tliststring, {
	int1 = [] :: [string()]                                   %% 字符串列表（含空串）
}).
%% list[union]：元素是 record，验证列表嵌套记录
-record(tlistunion, {
	int1 = [] :: [#union{}]                                   %% union 记录列表
}).
%% 测试所有类型数据
%% 56 个字段一次覆盖全部标量与列表类型，主要防「某个类型少写/多写导致后面整体错位」
-record(allType, {
	flag = false :: boolean()                                 %% 标量 布尔
	, v8 = 0 :: int8()                                        %% 标量 有符号 8 位
	, uv8 = 0 :: uint8()                                      %% 标量 无符号 8 位
	, v16 = 0 :: int16()                                      %% 标量 有符号 16 位
	, uv16 = 0 :: uint16()                                    %% 标量 无符号 16 位
	, v32 = 0 :: int32()                                      %% 标量 有符号 32 位
	, uv32 = 0 :: uint32()                                    %% 标量 无符号 32 位
	, v64 = 0 :: int64()                                      %% 标量 有符号 64 位
	, uv64 = 0 :: uint64()                                    %% 标量 无符号 64 位
	, inte8 = 0 :: integer()                                  %% 变长整数，值域同 int8
	, uinte8 = 0 :: integer()                                 %% 变长整数，值域同 uint8
	, inte16 = 0 :: integer()                                 %% 变长整数，值域同 int16
	, uinte16 = 0 :: integer()                                %% 变长整数，值域同 uint16
	, inte32 = 0 :: integer()                                 %% 变长整数，值域同 int32
	, uinte32 = 0 :: integer()                                %% 变长整数，值域同 uint32
	, inte64 = 0 :: integer()                                 %% 变长整数，值域同 int64
	, uinte64 = 0 :: integer()                                %% 变长整数，值域同 uint64
	, num8 = 0 :: number()                                    %% 数值，整数形态，值域同 int8
	, unum8 = 0 :: number()                                   %% 数值，整数形态，值域同 uint8
	, num16 = 0 :: number()                                   %% 数值，整数形态，值域同 int16
	, unum16 = 0 :: number()                                  %% 数值，整数形态，值域同 uint16
	, num32 = 0 :: number()                                   %% 数值，整数形态，值域同 int32
	, unum32 = 0 :: number()                                  %% 数值，整数形态，值域同 uint32
	, num64 = 0 :: number()                                   %% 数值，整数形态，值域同 int64
	, unum64 = 0 :: number()                                  %% 数值，整数形态，值域同 uint64
	, numfloat = 0 :: number()                                %% 数值，浮点形态
	, numdouble = 0 :: number()                               %% 数值，双精度浮点形态
	, f32 = 0.0 :: float()                                    %% 标量 单精度
	, f64 = 0.0 :: double()                                   %% 标量 双精度
	, string1 = "" :: string()                                %% 英文
	, string2 = "" :: string()                                %% 汉字
	, uval = undefined :: #union{}                            %% 嵌套 record
	, lbool = [] :: [boolean()]                               %% bool 列表
	, lint8 = [] :: [int8()]                                  %% int8 列表
	, luint8 = [] :: [uint8()]                                %% uint8 列表
	, lint16 = [] :: [int16()]                                %% int16 列表
	, luint16 = [] :: [uint16()]                              %% uint16 列表
	, lint32 = [] :: [int32()]                                %% int32 列表
	, luint32 = [] :: [uint32()]                              %% uint32 列表
	, lint64 = [] :: [int64()]                                %% int64 列表
	, luint64 = [] :: [uint64()]                              %% uint64 列表
	, linte8 = [] :: [integer()]                              %% 变长整数列表，值域同 int8
	, linte16 = [] :: [integer()]                             %% 变长整数列表，值域同 int16
	, linte32 = [] :: [integer()]                             %% 变长整数列表，值域同 int32
	, linte64 = [] :: [integer()]                             %% 变长整数列表，值域同 int64
	, lnum8 = [] :: [number()]                                %% 数值列表，整数形态，值域同 int8
	, lnum16 = [] :: [number()]                               %% 数值列表，整数形态，值域同 int16
	, lnum32 = [] :: [number()]                               %% 数值列表，整数形态，值域同 int32
	, lnum64 = [] :: [number()]                               %% 数值列表，整数形态，值域同 int64
	, lnfloat32 = [] :: [number()]                            %% 数值列表，浮点形态（单精度量级）
	, lnfloat64 = [] :: [number()]                            %% 数值列表，浮点形态（双精度量级）
	, lfloat = [] :: [float()]                                %% 单精度列表
	, ldouble = [] :: [double()]                              %% 双精度列表
	, lstring = [] :: [string()]                              %% 字符串列表
	, lunion = [] :: [#union{}]                               %% record 列表
}).
%% 空协议：一个字段都没有，验证空 record 也能正常编解码
-record(testnull, {
	}).
%% binary：原始字节串没有长度以外的解释，两种形态都要能往返
-record(tbinary, {
	data = <<>> :: binary()                                   %% 单块二进制
	, chunks = [] :: [binary()]                               %% 二进制分片列表
}).
%% map：三种键值组合，值既可以是标量也可以是 record
-record(tmap, {
	attrs = undefined :: undefined | #{string() => int32()}   %% string -> int32
	, names = undefined :: undefined | #{int32() => string()} %% int32 -> string
	, phones = undefined :: undefined | #{string() => #phoneNumber{}} %% string -> record
}).
%% oneof：两个互斥分支组，未选中的那组不占字节
-record(toneof, {
	reason = 0 :: int32()                                     %% 固定字段，用来验证 oneof 不影响前后字段偏移
	, item = undefined :: undefined | {gold, int32()} | {coupon, string()} | {phone, #phoneNumber{}} %% 奖励一
	, item2 = undefined :: undefined | {gold, int32()} | {coupon, string()} | {phone, #phoneNumber{}} %% 奖励二
	, tip = "" :: string()                                    %% 提示语
}).
%% bytes：与 binary 完全同构的原始字节串，唯一区别是长度前缀 16 位 -> 32 位
%% （上限从 65535 放宽到 4294967295），用来验证四语言对 32 位前缀的处理一致。
-record(tbytes, {
	data = <<>> :: binary()                                   %% 单块原始字节，32 位长度前缀
	, chunks = [] :: [binary()]                               %% 分片列表，每个元素同样 32 位前缀
}).
%% bytes 在复合类型里的分支：map 的 value 与 oneof 的分支。
%% 这两处的代码路径跟单字段 / list 不同（map 的 K/V 走 encodeValue/decodeValue，
%% oneof 走 buildOneofEncode/Decode），此前没有协议用到，等于从没被执行过。
-record(tbytesmap, {
	blobs = undefined :: undefined | #{string() => binary()}  %% key 16 位前缀 / value 32 位前缀，同一 map 内两种宽度
	, code = 0 :: int32()                                     %% 固定字段，验证 oneof 不影响前后字段偏移
	, payload = undefined :: undefined | {num, int32()} | {blob, binary()}
}).

-endif.
