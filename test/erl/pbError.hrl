%% genProto 自动生成, 请勿手动修改 | 内容指纹 65ff66dc
-ifndef(__pbError_h__).
-define(__pbError_h__, true).

-include("pbTest.hrl").

%% person info
%% 注释 tttttt33 辅导费
%% 1111 tttttt33 辅导费
-record(person1, {
	name = "" :: string()                                     %% 名字
	, id = 0 :: int32()                                       %% 错误码 其他注释辅导费
	, email = "" :: string()                                  %% tttttt33 辅导费
	, phone = [] :: [#phoneNumber{}]                          %% list of phoneNumber，来自 0_test
}).

-endif.
