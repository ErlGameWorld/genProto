-- genProto 自动生成, 请勿手动修改 | 内容指纹 d3fe59e1
-- 模块 0_test -> pbTest：本文件由 genProto 按 mpdf 模块拆分生成
local M = {}

do
local test_mt = {}
test_mt.__index = test_mt

-- 测试协议 注释可以用 %% 也可以用 //
local function test()
	return setmetatable({
		msgId = 1,
		aa = "",  -- 唯一字段：验证只有一个成员的最小协议
	}, test_mt)
end

function test_mt:encode(byteArray)
	byteArray.write_string(self.aa)
	return byteArray
end

function test_mt:decode(byteArray)
	self.aa = byteArray.read_string()
end

function test_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(1)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.test = test
M.test_mt = test_mt
end

do
local phoneNumber_mt = {}
phoneNumber_mt.__index = phoneNumber_mt

-- phoneNumber info
-- 被 person / tmap / toneof 反复引用的叶子记录，是「嵌套 record」的最小样例
local function phoneNumber()
	return setmetatable({
		msgId = 2,
		number = {},  -- 电话号码
		type = 0,     -- 类型
	}, phoneNumber_mt)
end

function phoneNumber_mt:encode(byteArray)
	if self.number and next(self.number) then
		byteArray.write_uint8(1)
		byteArray = self.number:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_int32(self.type)
	return byteArray
end

function phoneNumber_mt:decode(byteArray)
	local isNilnumber = byteArray.read_uint8()
	if isNilnumber > 0 then
		self.number = test()
		self.number:decode(byteArray)
	else
		self.number = {}
	end
	self.type = byteArray.read_int32()
end

function phoneNumber_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(2)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.phoneNumber = phoneNumber
M.phoneNumber_mt = phoneNumber_mt
end

do
local person_mt = {}
person_mt.__index = person_mt

-- person info
-- 注释 tttttt33 辅导费
-- 1111 tttttt33 辅导费
local function person()
	return setmetatable({
		msgId = 3,
		name = "",   -- 名字
		id = 0,      -- 错误码 其他注释辅导费
		email = "",  -- fdfd tttttt33 辅导费
		phone = {},  -- list of phoneNumber
	}, person_mt)
end

function person_mt:encode(byteArray)
	byteArray.write_string(self.name)
	byteArray.write_int32(self.id)
	byteArray.write_string(self.email)
	byteArray.write_uint16(#(self.phone))
	for _, v in ipairs(self.phone) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function person_mt:decode(byteArray)
	self.name = byteArray.read_string()
	self.id = byteArray.read_int32()
	self.email = byteArray.read_string()
	local cntOfphone = byteArray.read_uint16()
	self.phone = {}
	for i = 1, cntOfphone do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.phone[i] = temp
	end
end

function person_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(3)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.person = person
M.person_mt = person_mt
end

do
local addressBook_mt = {}
addressBook_mt.__index = addressBook_mt

-- addressBook info
-- 两个 list[person]：验证 record 列表，以及同类型多列表不串值
local function addressBook()
	return setmetatable({
		msgId = 4,
		person = {},  -- 人员列表
		other = {},   -- 第二个人员列表（内容与上一字段独立）
	}, addressBook_mt)
end

function addressBook_mt:encode(byteArray)
	byteArray.write_uint16(#(self.person))
	for _, v in ipairs(self.person) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.other))
	for _, v in ipairs(self.other) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function addressBook_mt:decode(byteArray)
	local cntOfperson = byteArray.read_uint16()
	self.person = {}
	for i = 1, cntOfperson do
		local temp = person()
			temp:decode(byteArray)
		self.person[i] = temp
	end
	local cntOfother = byteArray.read_uint16()
	self.other = {}
	for i = 1, cntOfother do
		local temp = person()
			temp:decode(byteArray)
		self.other[i] = temp
	end
end

function addressBook_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(4)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.addressBook = addressBook
M.addressBook_mt = addressBook_mt
end

do
local union_mt = {}
union_mt.__index = union_mt

-- 被 allType / tlistunion 复用的普通记录，字段故意做成「一复杂一简单」
local function union()
	return setmetatable({
		msgId = 5,
		test = "",  -- 字符串载荷
		type = 0,   -- 类型标记，配合 test 判断载荷怎么解释
	}, union_mt)
end

function union_mt:encode(byteArray)
	byteArray.write_string(self.test)
	byteArray.write_int32(self.type)
	return byteArray
end

function union_mt:decode(byteArray)
	self.test = byteArray.read_string()
	self.type = byteArray.read_int32()
end

function union_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(5)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.union = union
M.union_mt = union_mt
end

do
local tbool_mt = {}
tbool_mt.__index = tbool_mt

-- 布尔标量
local function tbool()
	return setmetatable({
		msgId = 6,
		flag = false,  -- 真 / 假
	}, tbool_mt)
end

function tbool_mt:encode(byteArray)
	byteArray.write_bool(self.flag)
	return byteArray
end

function tbool_mt:decode(byteArray)
	self.flag = byteArray.read_bool()
end

function tbool_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(6)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tbool = tbool
M.tbool_mt = tbool_mt
end

do
local tint8_mt = {}
tint8_mt.__index = tint8_mt

-- int8（有符号 1 字节）
local function tint8()
	return setmetatable({
		msgId = 7,
		int1 = 0,  -- int8 值1
		int2 = 0,  -- int8 值2（验证同类型多字段互不影响）
	}, tint8_mt)
end

function tint8_mt:encode(byteArray)
	byteArray.write_int8(self.int1)
	byteArray.write_int8(self.int2)
	return byteArray
end

function tint8_mt:decode(byteArray)
	self.int1 = byteArray.read_int8()
	self.int2 = byteArray.read_int8()
end

function tint8_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(7)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tint8 = tint8
M.tint8_mt = tint8_mt
end

do
local tuint8_mt = {}
tuint8_mt.__index = tuint8_mt

-- uint8（无符号 1 字节）
local function tuint8()
	return setmetatable({
		msgId = 8,
		int1 = 0,  -- uint8 值1
		int2 = 0,  -- uint8 值2
	}, tuint8_mt)
end

function tuint8_mt:encode(byteArray)
	byteArray.write_uint8(self.int1)
	byteArray.write_uint8(self.int2)
	return byteArray
end

function tuint8_mt:decode(byteArray)
	self.int1 = byteArray.read_uint8()
	self.int2 = byteArray.read_uint8()
end

function tuint8_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(8)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tuint8 = tuint8
M.tuint8_mt = tuint8_mt
end

do
local tint16_mt = {}
tint16_mt.__index = tint16_mt

-- int16（有符号 2 字节，大端）
local function tint16()
	return setmetatable({
		msgId = 9,
		int1 = 0,  -- int16 值1
		int2 = 0,  -- int16 值2
	}, tint16_mt)
end

function tint16_mt:encode(byteArray)
	byteArray.write_int16(self.int1)
	byteArray.write_int16(self.int2)
	return byteArray
end

function tint16_mt:decode(byteArray)
	self.int1 = byteArray.read_int16()
	self.int2 = byteArray.read_int16()
end

function tint16_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(9)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tint16 = tint16
M.tint16_mt = tint16_mt
end

do
local tuint16_mt = {}
tuint16_mt.__index = tuint16_mt

-- uint16（无符号 2 字节，大端）
local function tuint16()
	return setmetatable({
		msgId = 10,
		int1 = 0,  -- uint16 值1
		int2 = 0,  -- uint16 值2
	}, tuint16_mt)
end

function tuint16_mt:encode(byteArray)
	byteArray.write_uint16(self.int1)
	byteArray.write_uint16(self.int2)
	return byteArray
end

function tuint16_mt:decode(byteArray)
	self.int1 = byteArray.read_uint16()
	self.int2 = byteArray.read_uint16()
end

function tuint16_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(10)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tuint16 = tuint16
M.tuint16_mt = tuint16_mt
end

do
local tint32_mt = {}
tint32_mt.__index = tint32_mt

-- int32 ×10：连续同类型字段，验证临时变量按字段递增而不是复用
local function tint32()
	return setmetatable({
		msgId = 11,
		int1 = 0,   -- int32 值1
		int2 = 0,   -- int32 值2
		int3 = 0,   -- int32 值3
		int4 = 0,   -- int32 值4
		int5 = 0,   -- int32 值5
		int6 = 0,   -- int32 值6
		int7 = 0,   -- int32 值7
		int8 = 0,   -- int32 值8
		int9 = 0,   -- int32 值9
		int10 = 0,  -- int32 值10
	}, tint32_mt)
end

function tint32_mt:encode(byteArray)
	byteArray.write_int32(self.int1)
	byteArray.write_int32(self.int2)
	byteArray.write_int32(self.int3)
	byteArray.write_int32(self.int4)
	byteArray.write_int32(self.int5)
	byteArray.write_int32(self.int6)
	byteArray.write_int32(self.int7)
	byteArray.write_int32(self.int8)
	byteArray.write_int32(self.int9)
	byteArray.write_int32(self.int10)
	return byteArray
end

function tint32_mt:decode(byteArray)
	self.int1 = byteArray.read_int32()
	self.int2 = byteArray.read_int32()
	self.int3 = byteArray.read_int32()
	self.int4 = byteArray.read_int32()
	self.int5 = byteArray.read_int32()
	self.int6 = byteArray.read_int32()
	self.int7 = byteArray.read_int32()
	self.int8 = byteArray.read_int32()
	self.int9 = byteArray.read_int32()
	self.int10 = byteArray.read_int32()
end

function tint32_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(11)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tint32 = tint32
M.tint32_mt = tint32_mt
end

do
local tuint32_mt = {}
tuint32_mt.__index = tuint32_mt

-- uint32（无符号 4 字节）
local function tuint32()
	return setmetatable({
		msgId = 12,
		int1 = 0,  -- uint32 值1
		int2 = 0,  -- uint32 值2
	}, tuint32_mt)
end

function tuint32_mt:encode(byteArray)
	byteArray.write_uint32(self.int1)
	byteArray.write_uint32(self.int2)
	return byteArray
end

function tuint32_mt:decode(byteArray)
	self.int1 = byteArray.read_uint32()
	self.int2 = byteArray.read_uint32()
end

function tuint32_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(12)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tuint32 = tuint32
M.tuint32_mt = tuint32_mt
end

do
local tint64_mt = {}
tint64_mt.__index = tint64_mt

-- int64（有符号 8 字节）
local function tint64()
	return setmetatable({
		msgId = 13,
		int1 = 0,  -- int64 值1
		int2 = 0,  -- int64 值2
	}, tint64_mt)
end

function tint64_mt:encode(byteArray)
	byteArray.write_int64(self.int1)
	byteArray.write_int64(self.int2)
	return byteArray
end

function tint64_mt:decode(byteArray)
	self.int1 = byteArray.read_int64()
	self.int2 = byteArray.read_int64()
end

function tint64_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(13)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tint64 = tint64
M.tint64_mt = tint64_mt
end

do
local tuint64_mt = {}
tuint64_mt.__index = tuint64_mt

-- uint64（无符号 8 字节）
local function tuint64()
	return setmetatable({
		msgId = 14,
		int1 = 0,  -- uint64 值1
		int2 = 0,  -- uint64 值2
	}, tuint64_mt)
end

function tuint64_mt:encode(byteArray)
	byteArray.write_uint64(self.int1)
	byteArray.write_uint64(self.int2)
	return byteArray
end

function tuint64_mt:decode(byteArray)
	self.int1 = byteArray.read_uint64()
	self.int2 = byteArray.read_uint64()
end

function tuint64_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(14)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tuint64 = tuint64
M.tuint64_mt = tuint64_mt
end

do
local tinteger_mt = {}
tinteger_mt.__index = tinteger_mt

-- integer ×8：变长整数（zigzag），和大端定宽的 intN 是两套编码
local function tinteger()
	return setmetatable({
		msgId = 15,
		int1 = 0,  -- 变长整数 值1
		int2 = 0,  -- 变长整数 值2
		int3 = 0,  -- 变长整数 值3
		int4 = 0,  -- 变长整数 值4
		int5 = 0,  -- 变长整数 值5
		int6 = 0,  -- 变长整数 值6
		int7 = 0,  -- 变长整数 值7
		int8 = 0,  -- 变长整数 值8
	}, tinteger_mt)
end

function tinteger_mt:encode(byteArray)
	byteArray.write_integer(self.int1)
	byteArray.write_integer(self.int2)
	byteArray.write_integer(self.int3)
	byteArray.write_integer(self.int4)
	byteArray.write_integer(self.int5)
	byteArray.write_integer(self.int6)
	byteArray.write_integer(self.int7)
	byteArray.write_integer(self.int8)
	return byteArray
end

function tinteger_mt:decode(byteArray)
	self.int1 = byteArray.read_integer()
	self.int2 = byteArray.read_integer()
	self.int3 = byteArray.read_integer()
	self.int4 = byteArray.read_integer()
	self.int5 = byteArray.read_integer()
	self.int6 = byteArray.read_integer()
	self.int7 = byteArray.read_integer()
	self.int8 = byteArray.read_integer()
end

function tinteger_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(15)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tinteger = tinteger
M.tinteger_mt = tinteger_mt
end

do
local tnumber_mt = {}
tnumber_mt.__index = tnumber_mt

-- number ×10：数值类型，整数/浮点自适应，和 integer 的区别在浮点也能装
local function tnumber()
	return setmetatable({
		msgId = 16,
		int1 = 0,    -- number 值1
		int2 = 0,    -- number 值2
		int3 = 0,    -- number 值3
		int4 = 0,    -- number 值4
		int5 = 0,    -- number 值5
		int6 = 0,    -- number 值6
		int7 = 0,    -- number 值7
		int8 = 0,    -- number 值8
		float1 = 0,  -- number 里存的浮点值1
		float2 = 0,  -- number 里存的浮点值2
	}, tnumber_mt)
end

function tnumber_mt:encode(byteArray)
	byteArray.write_number(self.int1)
	byteArray.write_number(self.int2)
	byteArray.write_number(self.int3)
	byteArray.write_number(self.int4)
	byteArray.write_number(self.int5)
	byteArray.write_number(self.int6)
	byteArray.write_number(self.int7)
	byteArray.write_number(self.int8)
	byteArray.write_number(self.float1)
	byteArray.write_number(self.float2)
	return byteArray
end

function tnumber_mt:decode(byteArray)
	self.int1 = byteArray.read_number()
	self.int2 = byteArray.read_number()
	self.int3 = byteArray.read_number()
	self.int4 = byteArray.read_number()
	self.int5 = byteArray.read_number()
	self.int6 = byteArray.read_number()
	self.int7 = byteArray.read_number()
	self.int8 = byteArray.read_number()
	self.float1 = byteArray.read_number()
	self.float2 = byteArray.read_number()
end

function tnumber_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(16)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tnumber = tnumber
M.tnumber_mt = tnumber_mt
end

do
local tfloat_mt = {}
tfloat_mt.__index = tfloat_mt

-- float（4 字节单精度）
local function tfloat()
	return setmetatable({
		msgId = 17,
		int1 = 0,  -- 单精度 值1
		int2 = 0,  -- 单精度 值2
	}, tfloat_mt)
end

function tfloat_mt:encode(byteArray)
	byteArray.write_float(self.int1)
	byteArray.write_float(self.int2)
	return byteArray
end

function tfloat_mt:decode(byteArray)
	self.int1 = byteArray.read_float()
	self.int2 = byteArray.read_float()
end

function tfloat_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(17)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tfloat = tfloat
M.tfloat_mt = tfloat_mt
end

do
local tdouble_mt = {}
tdouble_mt.__index = tdouble_mt

-- double（8 字节双精度）
local function tdouble()
	return setmetatable({
		msgId = 18,
		int1 = 0,  -- 双精度 值1
		int2 = 0,  -- 双精度 值2
	}, tdouble_mt)
end

function tdouble_mt:encode(byteArray)
	byteArray.write_double(self.int1)
	byteArray.write_double(self.int2)
	return byteArray
end

function tdouble_mt:decode(byteArray)
	self.int1 = byteArray.read_double()
	self.int2 = byteArray.read_double()
end

function tdouble_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(18)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tdouble = tdouble
M.tdouble_mt = tdouble_mt
end

do
local tstring_mt = {}
tstring_mt.__index = tstring_mt

-- string：2 字节长度前缀 + UTF-8 字节，空串和非空都要能往返
local function tstring()
	return setmetatable({
		msgId = 19,
		int1 = "",  -- 字符串 值1
		int2 = "",  -- 字符串 值2
	}, tstring_mt)
end

function tstring_mt:encode(byteArray)
	byteArray.write_string(self.int1)
	byteArray.write_string(self.int2)
	return byteArray
end

function tstring_mt:decode(byteArray)
	self.int1 = byteArray.read_string()
	self.int2 = byteArray.read_string()
end

function tstring_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(19)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tstring = tstring
M.tstring_mt = tstring_mt
end

do
local tlistbool_mt = {}
tlistbool_mt.__index = tlistbool_mt

-- list[bool]
local function tlistbool()
	return setmetatable({
		msgId = 20,
		int1 = {},  -- 布尔列表
	}, tlistbool_mt)
end

function tlistbool_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_bool_list(self.int1)
	return byteArray
end

function tlistbool_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_bool_list(cntOfint1)
end

function tlistbool_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(20)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistbool = tlistbool
M.tlistbool_mt = tlistbool_mt
end

do
local tlistint8_mt = {}
tlistint8_mt.__index = tlistint8_mt

-- list[int8]
local function tlistint8()
	return setmetatable({
		msgId = 21,
		int1 = {},  -- int8 列表
	}, tlistint8_mt)
end

function tlistint8_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_int8_list(self.int1)
	return byteArray
end

function tlistint8_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_int8_list(cntOfint1)
end

function tlistint8_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(21)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistint8 = tlistint8
M.tlistint8_mt = tlistint8_mt
end

do
local tlistuint8_mt = {}
tlistuint8_mt.__index = tlistuint8_mt

-- list[uint8]
local function tlistuint8()
	return setmetatable({
		msgId = 22,
		int1 = {},  -- uint8 列表
	}, tlistuint8_mt)
end

function tlistuint8_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_uint8_list(self.int1)
	return byteArray
end

function tlistuint8_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_uint8_list(cntOfint1)
end

function tlistuint8_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(22)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistuint8 = tlistuint8
M.tlistuint8_mt = tlistuint8_mt
end

do
local tlistint16_mt = {}
tlistint16_mt.__index = tlistint16_mt

-- list[int16]
local function tlistint16()
	return setmetatable({
		msgId = 23,
		int1 = {},  -- int16 列表
	}, tlistint16_mt)
end

function tlistint16_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_int16_list(self.int1)
	return byteArray
end

function tlistint16_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_int16_list(cntOfint1)
end

function tlistint16_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(23)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistint16 = tlistint16
M.tlistint16_mt = tlistint16_mt
end

do
local tlistuint16_mt = {}
tlistuint16_mt.__index = tlistuint16_mt

-- list[uint16]
local function tlistuint16()
	return setmetatable({
		msgId = 24,
		int1 = {},  -- uint16 列表
	}, tlistuint16_mt)
end

function tlistuint16_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_uint16_list(self.int1)
	return byteArray
end

function tlistuint16_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_uint16_list(cntOfint1)
end

function tlistuint16_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(24)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistuint16 = tlistuint16
M.tlistuint16_mt = tlistuint16_mt
end

do
local tlistint32_mt = {}
tlistint32_mt.__index = tlistint32_mt

-- list[int32]
local function tlistint32()
	return setmetatable({
		msgId = 25,
		int1 = {},  -- int32 列表
	}, tlistint32_mt)
end

function tlistint32_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_int32_list(self.int1)
	return byteArray
end

function tlistint32_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_int32_list(cntOfint1)
end

function tlistint32_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(25)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistint32 = tlistint32
M.tlistint32_mt = tlistint32_mt
end

do
local tlistuint32_mt = {}
tlistuint32_mt.__index = tlistuint32_mt

-- list[uint32]
local function tlistuint32()
	return setmetatable({
		msgId = 26,
		int1 = {},  -- uint32 列表
	}, tlistuint32_mt)
end

function tlistuint32_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_uint32_list(self.int1)
	return byteArray
end

function tlistuint32_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_uint32_list(cntOfint1)
end

function tlistuint32_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(26)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistuint32 = tlistuint32
M.tlistuint32_mt = tlistuint32_mt
end

do
local tlistint64_mt = {}
tlistint64_mt.__index = tlistint64_mt

-- list[int64]
local function tlistint64()
	return setmetatable({
		msgId = 27,
		int1 = {},  -- int64 列表
	}, tlistint64_mt)
end

function tlistint64_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_int64_list(self.int1)
	return byteArray
end

function tlistint64_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_int64_list(cntOfint1)
end

function tlistint64_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(27)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistint64 = tlistint64
M.tlistint64_mt = tlistint64_mt
end

do
local tlistuint64_mt = {}
tlistuint64_mt.__index = tlistuint64_mt

-- list[uint64]
local function tlistuint64()
	return setmetatable({
		msgId = 28,
		int1 = {},  -- uint64 列表
	}, tlistuint64_mt)
end

function tlistuint64_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_uint64_list(self.int1)
	return byteArray
end

function tlistuint64_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_uint64_list(cntOfint1)
end

function tlistuint64_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(28)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistuint64 = tlistuint64
M.tlistuint64_mt = tlistuint64_mt
end

do
local tlistinteger_mt = {}
tlistinteger_mt.__index = tlistinteger_mt

-- list[integer]
local function tlistinteger()
	return setmetatable({
		msgId = 29,
		int1 = {},  -- 变长整数列表
	}, tlistinteger_mt)
end

function tlistinteger_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	for _, v in ipairs(self.int1) do
		byteArray.write_integer(v)
	end
	return byteArray
end

function tlistinteger_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = {}
	for i = 1, cntOfint1 do
		self.int1[i] = byteArray.read_integer()
	end
end

function tlistinteger_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(29)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistinteger = tlistinteger
M.tlistinteger_mt = tlistinteger_mt
end

do
local tlistnumber_mt = {}
tlistnumber_mt.__index = tlistnumber_mt

-- list[number]
local function tlistnumber()
	return setmetatable({
		msgId = 30,
		int1 = {},  -- number 列表
	}, tlistnumber_mt)
end

function tlistnumber_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	for _, v in ipairs(self.int1) do
		byteArray.write_number(v)
	end
	return byteArray
end

function tlistnumber_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = {}
	for i = 1, cntOfint1 do
		self.int1[i] = byteArray.read_number()
	end
end

function tlistnumber_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(30)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistnumber = tlistnumber
M.tlistnumber_mt = tlistnumber_mt
end

do
local tlistfloat_mt = {}
tlistfloat_mt.__index = tlistfloat_mt

-- list[float]
local function tlistfloat()
	return setmetatable({
		msgId = 31,
		int1 = {},  -- 单精度列表
	}, tlistfloat_mt)
end

function tlistfloat_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_float_list(self.int1)
	return byteArray
end

function tlistfloat_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_float_list(cntOfint1)
end

function tlistfloat_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(31)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistfloat = tlistfloat
M.tlistfloat_mt = tlistfloat_mt
end

do
local tlistdouble_mt = {}
tlistdouble_mt.__index = tlistdouble_mt

-- list[double]
local function tlistdouble()
	return setmetatable({
		msgId = 32,
		int1 = {},  -- 双精度列表
	}, tlistdouble_mt)
end

function tlistdouble_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	byteArray.write_double_list(self.int1)
	return byteArray
end

function tlistdouble_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = byteArray.read_double_list(cntOfint1)
end

function tlistdouble_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(32)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistdouble = tlistdouble
M.tlistdouble_mt = tlistdouble_mt
end

do
local tliststring_mt = {}
tliststring_mt.__index = tliststring_mt

-- list[string]
local function tliststring()
	return setmetatable({
		msgId = 33,
		int1 = {},  -- 字符串列表（含空串）
	}, tliststring_mt)
end

function tliststring_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	for _, v in ipairs(self.int1) do
		byteArray.write_string(v)
	end
	return byteArray
end

function tliststring_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = {}
	for i = 1, cntOfint1 do
		self.int1[i] = byteArray.read_string()
	end
end

function tliststring_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(33)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tliststring = tliststring
M.tliststring_mt = tliststring_mt
end

do
local tlistunion_mt = {}
tlistunion_mt.__index = tlistunion_mt

-- list[union]：元素是 record，验证列表嵌套记录
local function tlistunion()
	return setmetatable({
		msgId = 34,
		int1 = {},  -- union 记录列表
	}, tlistunion_mt)
end

function tlistunion_mt:encode(byteArray)
	byteArray.write_uint16(#(self.int1))
	for _, v in ipairs(self.int1) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function tlistunion_mt:decode(byteArray)
	local cntOfint1 = byteArray.read_uint16()
	self.int1 = {}
	for i = 1, cntOfint1 do
		local temp = union()
			temp:decode(byteArray)
		self.int1[i] = temp
	end
end

function tlistunion_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(34)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tlistunion = tlistunion
M.tlistunion_mt = tlistunion_mt
end

do
local allType_mt = {}
allType_mt.__index = allType_mt

-- 测试所有类型数据
-- 56 个字段一次覆盖全部标量与列表类型，主要防「某个类型少写/多写导致后面整体错位」
local function allType()
	return setmetatable({
		msgId = 35,
		flag = false,    -- 标量 布尔
		v8 = 0,          -- 标量 有符号 8 位
		uv8 = 0,         -- 标量 无符号 8 位
		v16 = 0,         -- 标量 有符号 16 位
		uv16 = 0,        -- 标量 无符号 16 位
		v32 = 0,         -- 标量 有符号 32 位
		uv32 = 0,        -- 标量 无符号 32 位
		v64 = 0,         -- 标量 有符号 64 位
		uv64 = 0,        -- 标量 无符号 64 位
		inte8 = 0,       -- 变长整数，值域同 int8
		uinte8 = 0,      -- 变长整数，值域同 uint8
		inte16 = 0,      -- 变长整数，值域同 int16
		uinte16 = 0,     -- 变长整数，值域同 uint16
		inte32 = 0,      -- 变长整数，值域同 int32
		uinte32 = 0,     -- 变长整数，值域同 uint32
		inte64 = 0,      -- 变长整数，值域同 int64
		uinte64 = 0,     -- 变长整数，值域同 uint64
		num8 = 0,        -- 数值，整数形态，值域同 int8
		unum8 = 0,       -- 数值，整数形态，值域同 uint8
		num16 = 0,       -- 数值，整数形态，值域同 int16
		unum16 = 0,      -- 数值，整数形态，值域同 uint16
		num32 = 0,       -- 数值，整数形态，值域同 int32
		unum32 = 0,      -- 数值，整数形态，值域同 uint32
		num64 = 0,       -- 数值，整数形态，值域同 int64
		unum64 = 0,      -- 数值，整数形态，值域同 uint64
		numfloat = 0,    -- 数值，浮点形态
		numdouble = 0,   -- 数值，双精度浮点形态
		f32 = 0,         -- 标量 单精度
		f64 = 0,         -- 标量 双精度
		string1 = "",    -- 英文
		string2 = "",    -- 汉字
		uval = {},       -- 嵌套 record
		lbool = {},      -- bool 列表
		lint8 = {},      -- int8 列表
		luint8 = {},     -- uint8 列表
		lint16 = {},     -- int16 列表
		luint16 = {},    -- uint16 列表
		lint32 = {},     -- int32 列表
		luint32 = {},    -- uint32 列表
		lint64 = {},     -- int64 列表
		luint64 = {},    -- uint64 列表
		linte8 = {},     -- 变长整数列表，值域同 int8
		linte16 = {},    -- 变长整数列表，值域同 int16
		linte32 = {},    -- 变长整数列表，值域同 int32
		linte64 = {},    -- 变长整数列表，值域同 int64
		lnum8 = {},      -- 数值列表，整数形态，值域同 int8
		lnum16 = {},     -- 数值列表，整数形态，值域同 int16
		lnum32 = {},     -- 数值列表，整数形态，值域同 int32
		lnum64 = {},     -- 数值列表，整数形态，值域同 int64
		lnfloat32 = {},  -- 数值列表，浮点形态（单精度量级）
		lnfloat64 = {},  -- 数值列表，浮点形态（双精度量级）
		lfloat = {},     -- 单精度列表
		ldouble = {},    -- 双精度列表
		lstring = {},    -- 字符串列表
		lunion = {},     -- record 列表
	}, allType_mt)
end

function allType_mt:encode(byteArray)
	byteArray.write_bool(self.flag)
	byteArray.write_int8(self.v8)
	byteArray.write_uint8(self.uv8)
	byteArray.write_int16(self.v16)
	byteArray.write_uint16(self.uv16)
	byteArray.write_int32(self.v32)
	byteArray.write_uint32(self.uv32)
	byteArray.write_int64(self.v64)
	byteArray.write_uint64(self.uv64)
	byteArray.write_integer(self.inte8)
	byteArray.write_integer(self.uinte8)
	byteArray.write_integer(self.inte16)
	byteArray.write_integer(self.uinte16)
	byteArray.write_integer(self.inte32)
	byteArray.write_integer(self.uinte32)
	byteArray.write_integer(self.inte64)
	byteArray.write_integer(self.uinte64)
	byteArray.write_number(self.num8)
	byteArray.write_number(self.unum8)
	byteArray.write_number(self.num16)
	byteArray.write_number(self.unum16)
	byteArray.write_number(self.num32)
	byteArray.write_number(self.unum32)
	byteArray.write_number(self.num64)
	byteArray.write_number(self.unum64)
	byteArray.write_number(self.numfloat)
	byteArray.write_number(self.numdouble)
	byteArray.write_float(self.f32)
	byteArray.write_double(self.f64)
	byteArray.write_string(self.string1)
	byteArray.write_string(self.string2)
	if self.uval and next(self.uval) then
		byteArray.write_uint8(1)
		byteArray = self.uval:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_uint16(#(self.lbool))
	byteArray.write_bool_list(self.lbool)
	byteArray.write_uint16(#(self.lint8))
	byteArray.write_int8_list(self.lint8)
	byteArray.write_uint16(#(self.luint8))
	byteArray.write_uint8_list(self.luint8)
	byteArray.write_uint16(#(self.lint16))
	byteArray.write_int16_list(self.lint16)
	byteArray.write_uint16(#(self.luint16))
	byteArray.write_uint16_list(self.luint16)
	byteArray.write_uint16(#(self.lint32))
	byteArray.write_int32_list(self.lint32)
	byteArray.write_uint16(#(self.luint32))
	byteArray.write_uint32_list(self.luint32)
	byteArray.write_uint16(#(self.lint64))
	byteArray.write_int64_list(self.lint64)
	byteArray.write_uint16(#(self.luint64))
	byteArray.write_uint64_list(self.luint64)
	byteArray.write_uint16(#(self.linte8))
	for _, v in ipairs(self.linte8) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.linte16))
	for _, v in ipairs(self.linte16) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.linte32))
	for _, v in ipairs(self.linte32) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.linte64))
	for _, v in ipairs(self.linte64) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.lnum8))
	for _, v in ipairs(self.lnum8) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnum16))
	for _, v in ipairs(self.lnum16) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnum32))
	for _, v in ipairs(self.lnum32) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnum64))
	for _, v in ipairs(self.lnum64) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnfloat32))
	for _, v in ipairs(self.lnfloat32) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnfloat64))
	for _, v in ipairs(self.lnfloat64) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lfloat))
	byteArray.write_float_list(self.lfloat)
	byteArray.write_uint16(#(self.ldouble))
	byteArray.write_double_list(self.ldouble)
	byteArray.write_uint16(#(self.lstring))
	for _, v in ipairs(self.lstring) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.lunion))
	for _, v in ipairs(self.lunion) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function allType_mt:decode(byteArray)
	self.flag = byteArray.read_bool()
	self.v8 = byteArray.read_int8()
	self.uv8 = byteArray.read_uint8()
	self.v16 = byteArray.read_int16()
	self.uv16 = byteArray.read_uint16()
	self.v32 = byteArray.read_int32()
	self.uv32 = byteArray.read_uint32()
	self.v64 = byteArray.read_int64()
	self.uv64 = byteArray.read_uint64()
	self.inte8 = byteArray.read_integer()
	self.uinte8 = byteArray.read_integer()
	self.inte16 = byteArray.read_integer()
	self.uinte16 = byteArray.read_integer()
	self.inte32 = byteArray.read_integer()
	self.uinte32 = byteArray.read_integer()
	self.inte64 = byteArray.read_integer()
	self.uinte64 = byteArray.read_integer()
	self.num8 = byteArray.read_number()
	self.unum8 = byteArray.read_number()
	self.num16 = byteArray.read_number()
	self.unum16 = byteArray.read_number()
	self.num32 = byteArray.read_number()
	self.unum32 = byteArray.read_number()
	self.num64 = byteArray.read_number()
	self.unum64 = byteArray.read_number()
	self.numfloat = byteArray.read_number()
	self.numdouble = byteArray.read_number()
	self.f32 = byteArray.read_float()
	self.f64 = byteArray.read_double()
	self.string1 = byteArray.read_string()
	self.string2 = byteArray.read_string()
	local isNiluval = byteArray.read_uint8()
	if isNiluval > 0 then
		self.uval = union()
		self.uval:decode(byteArray)
	else
		self.uval = {}
	end
	local cntOflbool = byteArray.read_uint16()
	self.lbool = byteArray.read_bool_list(cntOflbool)
	local cntOflint8 = byteArray.read_uint16()
	self.lint8 = byteArray.read_int8_list(cntOflint8)
	local cntOfluint8 = byteArray.read_uint16()
	self.luint8 = byteArray.read_uint8_list(cntOfluint8)
	local cntOflint16 = byteArray.read_uint16()
	self.lint16 = byteArray.read_int16_list(cntOflint16)
	local cntOfluint16 = byteArray.read_uint16()
	self.luint16 = byteArray.read_uint16_list(cntOfluint16)
	local cntOflint32 = byteArray.read_uint16()
	self.lint32 = byteArray.read_int32_list(cntOflint32)
	local cntOfluint32 = byteArray.read_uint16()
	self.luint32 = byteArray.read_uint32_list(cntOfluint32)
	local cntOflint64 = byteArray.read_uint16()
	self.lint64 = byteArray.read_int64_list(cntOflint64)
	local cntOfluint64 = byteArray.read_uint16()
	self.luint64 = byteArray.read_uint64_list(cntOfluint64)
	local cntOflinte8 = byteArray.read_uint16()
	self.linte8 = {}
	for i = 1, cntOflinte8 do
		self.linte8[i] = byteArray.read_integer()
	end
	local cntOflinte16 = byteArray.read_uint16()
	self.linte16 = {}
	for i = 1, cntOflinte16 do
		self.linte16[i] = byteArray.read_integer()
	end
	local cntOflinte32 = byteArray.read_uint16()
	self.linte32 = {}
	for i = 1, cntOflinte32 do
		self.linte32[i] = byteArray.read_integer()
	end
	local cntOflinte64 = byteArray.read_uint16()
	self.linte64 = {}
	for i = 1, cntOflinte64 do
		self.linte64[i] = byteArray.read_integer()
	end
	local cntOflnum8 = byteArray.read_uint16()
	self.lnum8 = {}
	for i = 1, cntOflnum8 do
		self.lnum8[i] = byteArray.read_number()
	end
	local cntOflnum16 = byteArray.read_uint16()
	self.lnum16 = {}
	for i = 1, cntOflnum16 do
		self.lnum16[i] = byteArray.read_number()
	end
	local cntOflnum32 = byteArray.read_uint16()
	self.lnum32 = {}
	for i = 1, cntOflnum32 do
		self.lnum32[i] = byteArray.read_number()
	end
	local cntOflnum64 = byteArray.read_uint16()
	self.lnum64 = {}
	for i = 1, cntOflnum64 do
		self.lnum64[i] = byteArray.read_number()
	end
	local cntOflnfloat32 = byteArray.read_uint16()
	self.lnfloat32 = {}
	for i = 1, cntOflnfloat32 do
		self.lnfloat32[i] = byteArray.read_number()
	end
	local cntOflnfloat64 = byteArray.read_uint16()
	self.lnfloat64 = {}
	for i = 1, cntOflnfloat64 do
		self.lnfloat64[i] = byteArray.read_number()
	end
	local cntOflfloat = byteArray.read_uint16()
	self.lfloat = byteArray.read_float_list(cntOflfloat)
	local cntOfldouble = byteArray.read_uint16()
	self.ldouble = byteArray.read_double_list(cntOfldouble)
	local cntOflstring = byteArray.read_uint16()
	self.lstring = {}
	for i = 1, cntOflstring do
		self.lstring[i] = byteArray.read_string()
	end
	local cntOflunion = byteArray.read_uint16()
	self.lunion = {}
	for i = 1, cntOflunion do
		local temp = union()
			temp:decode(byteArray)
		self.lunion[i] = temp
	end
end

function allType_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(35)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.allType = allType
M.allType_mt = allType_mt
end

do
local testnull_mt = {}
testnull_mt.__index = testnull_mt

-- 空协议：一个字段都没有，验证空 record 也能正常编解码
local function testnull()
	return setmetatable({
		msgId = 36,
	}, testnull_mt)
end

function testnull_mt:encode(byteArray)
	return byteArray
end

function testnull_mt:decode(byteArray)
end

function testnull_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(36)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.testnull = testnull
M.testnull_mt = testnull_mt
end

do
local tbinary_mt = {}
tbinary_mt.__index = tbinary_mt

-- binary：原始字节串没有长度以外的解释，两种形态都要能往返
local function tbinary()
	return setmetatable({
		msgId = 37,
		data = "",    -- 单块二进制
		chunks = {},  -- 二进制分片列表
	}, tbinary_mt)
end

function tbinary_mt:encode(byteArray)
	byteArray.write_binary(self.data)
	byteArray.write_uint16(#(self.chunks))
	for _, v in ipairs(self.chunks) do
		byteArray.write_binary(v)
	end
	return byteArray
end

function tbinary_mt:decode(byteArray)
	self.data = byteArray.read_binary()
	local cntOfchunks = byteArray.read_uint16()
	self.chunks = {}
	for i = 1, cntOfchunks do
		self.chunks[i] = byteArray.read_binary()
	end
end

function tbinary_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(37)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tbinary = tbinary
M.tbinary_mt = tbinary_mt
end

do
local tmap_mt = {}
tmap_mt.__index = tmap_mt

-- map：三种键值组合，值既可以是标量也可以是 record
local function tmap()
	return setmetatable({
		msgId = 38,
		attrs = nil,   -- string -> int32
		names = nil,   -- int32 -> string
		phones = nil,  -- string -> record
	}, tmap_mt)
end

function tmap_mt:encode(byteArray)
	do
		local __map = self.attrs or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.attrs[__k])
		end
	end
	do
		local __map = self.names or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.names[__k])
		end
	end
	do
		local __map = self.phones or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.phones[__k]:encode(byteArray)
		end
	end
	return byteArray
end

function tmap_mt:decode(byteArray)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.attrs = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.names = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = phoneNumber()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.phones = __map
	end
end

function tmap_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(38)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tmap = tmap
M.tmap_mt = tmap_mt
end

do
local toneof_mt = {}
toneof_mt.__index = toneof_mt

-- oneof：两个互斥分支组，未选中的那组不占字节
local function toneof()
	return setmetatable({
		msgId = 39,
		reason = 0,   -- 固定字段，用来验证 oneof 不影响前后字段偏移
		item = nil,   -- 奖励一 [1=gold, 2=coupon, 3=phone]
		item2 = nil,  -- 奖励二 [1=gold, 2=coupon, 3=phone]
		tip = "",     -- 提示语
	}, toneof_mt)
end

function toneof_mt:encode(byteArray)
	byteArray.write_int32(self.reason)
	if not self.item then
		byteArray.write_uint8(0)
	else
		if self.item[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.item[2])
		elseif self.item[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.item[2])
		elseif self.item[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.item[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	if not self.item2 then
		byteArray.write_uint8(0)
	else
		if self.item2[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.item2[2])
		elseif self.item2[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.item2[2])
		elseif self.item2[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.item2[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	byteArray.write_string(self.tip)
	return byteArray
end

function toneof_mt:decode(byteArray)
	self.reason = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.item = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.item = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.item = {2, __ov}
		elseif __tag == 3 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.item = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.item2 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.item2 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.item2 = {2, __ov}
		elseif __tag == 3 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.item2 = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.tip = byteArray.read_string()
end

function toneof_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(39)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.toneof = toneof
M.toneof_mt = toneof_mt
end

do
local tbytes_mt = {}
tbytes_mt.__index = tbytes_mt

-- bytes：与 binary 完全同构的原始字节串，唯一区别是长度前缀 16 位 -> 32 位
-- （上限从 65535 放宽到 4294967295），用来验证四语言对 32 位前缀的处理一致。
local function tbytes()
	return setmetatable({
		msgId = 60,
		data = "",    -- 单块原始字节，32 位长度前缀
		chunks = {},  -- 分片列表，每个元素同样 32 位前缀
	}, tbytes_mt)
end

function tbytes_mt:encode(byteArray)
	byteArray.write_bytes(self.data)
	byteArray.write_uint16(#(self.chunks))
	for _, v in ipairs(self.chunks) do
		byteArray.write_bytes(v)
	end
	return byteArray
end

function tbytes_mt:decode(byteArray)
	self.data = byteArray.read_bytes()
	local cntOfchunks = byteArray.read_uint16()
	self.chunks = {}
	for i = 1, cntOfchunks do
		self.chunks[i] = byteArray.read_bytes()
	end
end

function tbytes_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(60)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tbytes = tbytes
M.tbytes_mt = tbytes_mt
end

do
local tbytesmap_mt = {}
tbytesmap_mt.__index = tbytesmap_mt

-- bytes 在复合类型里的分支：map 的 value 与 oneof 的分支。
-- 这两处的代码路径跟单字段 / list 不同（map 的 K/V 走 encodeValue/decodeValue，
-- oneof 走 buildOneofEncode/Decode），此前没有协议用到，等于从没被执行过。
local function tbytesmap()
	return setmetatable({
		msgId = 61,
		blobs = nil,    -- key 16 位前缀 / value 32 位前缀，同一 map 内两种宽度
		code = 0,       -- 固定字段，验证 oneof 不影响前后字段偏移
		payload = nil,  -- 1=num, 2=blob
	}, tbytesmap_mt)
end

function tbytesmap_mt:encode(byteArray)
	do
		local __map = self.blobs or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_bytes(self.blobs[__k])
		end
	end
	byteArray.write_int32(self.code)
	if not self.payload then
		byteArray.write_uint8(0)
	else
		if self.payload[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.payload[2])
		elseif self.payload[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_bytes(self.payload[2])
		else
			error("invalid oneof")
		end
	end
	return byteArray
end

function tbytesmap_mt:decode(byteArray)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_bytes()
			__map[__k] = __v
		end
		self.blobs = __map
	end
	self.code = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.payload = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.payload = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_bytes()
			self.payload = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
end

function tbytesmap_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(61)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tbytesmap = tbytesmap
M.tbytesmap_mt = tbytesmap_mt
end

return M
