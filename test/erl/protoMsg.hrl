%% genProto 自动生成, 请勿手动修改 | 内容指纹 6c8eb2d0
-ifndef(__protoMsg_h__).
-define(__protoMsg_h__, true).


-ifndef(__pbTypes__).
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

-define(ERR1, 1).		%% 辅导费
-define(ERR2, 2).		%% 444 
-define(ERR3, 3).		%% 辅导费
-define(ERR4, 4).		%% dfsf 
-define(ERR5, 5).		%% 其他注释辅导费 err6:dfff
-define(ERR7, 6).		%% def
-define(ERR8, 7).		%% 其他注释辅导费
-define(ERR6, 351).		%% dfff

-include("pbTest.hrl").
-include("pbError.hrl").
-include("pbCombo.hrl").
-include("pbBench.hrl").

-endif.
