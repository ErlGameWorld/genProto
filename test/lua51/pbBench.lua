-- genProto 自动生成, 请勿手动修改 | 内容指纹 cd0cf724
-- 模块 3_bench -> pbBench：本文件由 genProto 按 mpdf 模块拆分生成
local M = {}

do
local benchLeaf_mt = {}
benchLeaf_mt.__index = benchLeaf_mt

-- 基准测试用的叶子记录：比 comboLeaf 多一个 binary，方便压字节串编解码
local function benchLeaf()
	return setmetatable({
		msgId = 53,
		id = 0,     -- 叶节点编号
		tag = "",   -- 叶节点标签
		blob = "",  -- 附加二进制数据
	}, benchLeaf_mt)
end

function benchLeaf_mt:encode(byteArray)
	byteArray.write_int32(self.id)
	byteArray.write_string(self.tag)
	byteArray.write_binary(self.blob)
	return byteArray
end

function benchLeaf_mt:decode(byteArray)
	self.id = byteArray.read_int32()
	self.tag = byteArray.read_string()
	self.blob = byteArray.read_binary()
end

function benchLeaf_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(53)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.benchLeaf = benchLeaf
M.benchLeaf_mt = benchLeaf_mt
end

do
local tBenchScalar_mt = {}
tBenchScalar_mt.__index = tBenchScalar_mt

local function tBenchScalar()
	return setmetatable({
		msgId = 54,
		a1 = 0,      -- int32 第 1 个
		a2 = 0,      -- int32 第 2 个
		a3 = 0,      -- int32 第 3 个
		a4 = 0,      -- int32 第 4 个
		a5 = 0,      -- int32 第 5 个
		a6 = 0,      -- int32 第 6 个
		a7 = 0,      -- int32 第 7 个
		a8 = 0,      -- int32 第 8 个
		b1 = 0,      -- int64 第 1 个
		b2 = 0,      -- int64 第 2 个
		b3 = 0,      -- int64 第 3 个
		b4 = 0,      -- int64 第 4 个
		s1 = "",     -- 字符串 第 1 个
		s2 = "",     -- 字符串 第 2 个
		s3 = "",     -- 字符串 第 3 个
		s4 = "",     -- 字符串 第 4 个
		p1 = "",     -- binary 第 1 个
		p2 = "",     -- binary 第 2 个
		p3 = "",     -- binary 第 3 个
		p4 = "",     -- binary 第 4 个
		f1 = false,  -- 布尔第 1 个
		f2 = false,  -- 布尔第 2 个
		f3 = 0,      -- 单精度
		f4 = 0,      -- 双精度
	}, tBenchScalar_mt)
end

function tBenchScalar_mt:encode(byteArray)
	byteArray.write_int32(self.a1)
	byteArray.write_int32(self.a2)
	byteArray.write_int32(self.a3)
	byteArray.write_int32(self.a4)
	byteArray.write_int32(self.a5)
	byteArray.write_int32(self.a6)
	byteArray.write_int32(self.a7)
	byteArray.write_int32(self.a8)
	byteArray.write_int64(self.b1)
	byteArray.write_int64(self.b2)
	byteArray.write_int64(self.b3)
	byteArray.write_int64(self.b4)
	byteArray.write_string(self.s1)
	byteArray.write_string(self.s2)
	byteArray.write_string(self.s3)
	byteArray.write_string(self.s4)
	byteArray.write_binary(self.p1)
	byteArray.write_binary(self.p2)
	byteArray.write_binary(self.p3)
	byteArray.write_binary(self.p4)
	byteArray.write_bool(self.f1)
	byteArray.write_bool(self.f2)
	byteArray.write_float(self.f3)
	byteArray.write_double(self.f4)
	return byteArray
end

function tBenchScalar_mt:decode(byteArray)
	self.a1 = byteArray.read_int32()
	self.a2 = byteArray.read_int32()
	self.a3 = byteArray.read_int32()
	self.a4 = byteArray.read_int32()
	self.a5 = byteArray.read_int32()
	self.a6 = byteArray.read_int32()
	self.a7 = byteArray.read_int32()
	self.a8 = byteArray.read_int32()
	self.b1 = byteArray.read_int64()
	self.b2 = byteArray.read_int64()
	self.b3 = byteArray.read_int64()
	self.b4 = byteArray.read_int64()
	self.s1 = byteArray.read_string()
	self.s2 = byteArray.read_string()
	self.s3 = byteArray.read_string()
	self.s4 = byteArray.read_string()
	self.p1 = byteArray.read_binary()
	self.p2 = byteArray.read_binary()
	self.p3 = byteArray.read_binary()
	self.p4 = byteArray.read_binary()
	self.f1 = byteArray.read_bool()
	self.f2 = byteArray.read_bool()
	self.f3 = byteArray.read_float()
	self.f4 = byteArray.read_double()
end

function tBenchScalar_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(54)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchScalar = tBenchScalar
M.tBenchScalar_mt = tBenchScalar_mt
end

do
local tBenchList_mt = {}
tBenchList_mt.__index = tBenchList_mt

local function tBenchList()
	return setmetatable({
		msgId = 55,
		scores = {},  -- 大 int32 列表
		labels = {},  -- 字符串列表
		chunks = {},  -- binary 列表
		items = {},   -- 记录列表（本文件的叶子）
		extras = {},  -- 记录列表（2_combo 的叶子）
	}, tBenchList_mt)
end

function tBenchList_mt:encode(byteArray)
	byteArray.write_uint16(#(self.scores))
	byteArray.write_int32_list(self.scores)
	byteArray.write_uint16(#(self.labels))
	for _, v in ipairs(self.labels) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.chunks))
	for _, v in ipairs(self.chunks) do
		byteArray.write_binary(v)
	end
	byteArray.write_uint16(#(self.items))
	for _, v in ipairs(self.items) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.extras))
	for _, v in ipairs(self.extras) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function tBenchList_mt:decode(byteArray)
	local cntOfscores = byteArray.read_uint16()
	self.scores = byteArray.read_int32_list(cntOfscores)
	local cntOflabels = byteArray.read_uint16()
	self.labels = {}
	for i = 1, cntOflabels do
		self.labels[i] = byteArray.read_string()
	end
	local cntOfchunks = byteArray.read_uint16()
	self.chunks = {}
	for i = 1, cntOfchunks do
		self.chunks[i] = byteArray.read_binary()
	end
	local cntOfitems = byteArray.read_uint16()
	self.items = {}
	for i = 1, cntOfitems do
		local temp = benchLeaf()
			temp:decode(byteArray)
		self.items[i] = temp
	end
	local cntOfextras = byteArray.read_uint16()
	self.extras = {}
	for i = 1, cntOfextras do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.extras[i] = temp
	end
end

function tBenchList_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(55)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchList = tBenchList
M.tBenchList_mt = tBenchList_mt
end

do
local tBenchMap_mt = {}
tBenchMap_mt.__index = tBenchMap_mt

local function tBenchMap()
	return setmetatable({
		msgId = 56,
		attrs = nil,   -- string -> int32
		rev = nil,     -- int32 -> string
		lookup = nil,  -- string -> 记录
		phones = nil,  -- string -> 记录（0_test 的）
		tags = nil,    -- string -> string
	}, tBenchMap_mt)
end

function tBenchMap_mt:encode(byteArray)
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
		local __map = self.rev or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.rev[__k])
		end
	end
	do
		local __map = self.lookup or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.lookup[__k]:encode(byteArray)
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
	do
		local __map = self.tags or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_string(self.tags[__k])
		end
	end
	return byteArray
end

function tBenchMap_mt:decode(byteArray)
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
		self.rev = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = benchLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.lookup = __map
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
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.tags = __map
	end
end

function tBenchMap_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(56)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchMap = tBenchMap
M.tBenchMap_mt = tBenchMap_mt
end

do
local tBenchOneof_mt = {}
tBenchOneof_mt.__index = tBenchOneof_mt

local function tBenchOneof()
	return setmetatable({
		msgId = 57,
		seq = 0,        -- 序号，固定字段
		reward = nil,   -- 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		meta = nil,     -- 元信息 [1=code, 2=note]
		payload = nil,  -- 载荷 [1=raw, 2=text, 3=blob]
		tip = "",       -- 提示语，验证 oneof 之后的字段偏移
	}, tBenchOneof_mt)
end

function tBenchOneof_mt:encode(byteArray)
	byteArray.write_int32(self.seq)
	if not self.reward then
		byteArray.write_uint8(0)
	else
		if self.reward[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.reward[2])
		elseif self.reward[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.reward[2])
		elseif self.reward[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.reward[2]:encode(byteArray)
		elseif self.reward[1] == 4 then
			byteArray.write_uint8(4)
			byteArray = self.reward[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	if not self.meta then
		byteArray.write_uint8(0)
	else
		if self.meta[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.meta[2])
		elseif self.meta[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.meta[2])
		else
			error("invalid oneof")
		end
	end
	if not self.payload then
		byteArray.write_uint8(0)
	else
		if self.payload[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_binary(self.payload[2])
		elseif self.payload[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.payload[2])
		elseif self.payload[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.payload[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	byteArray.write_string(self.tip)
	return byteArray
end

function tBenchOneof_mt:decode(byteArray)
	self.seq = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.reward = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.reward = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.reward = {2, __ov}
		elseif __tag == 3 then
			__ov = benchLeaf()
			__ov:decode(byteArray)
			self.reward = {3, __ov}
		elseif __tag == 4 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.reward = {4, __ov}
		else
			error("invalid oneof tag")
		end
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.meta = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.meta = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.meta = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.payload = nil
		elseif __tag == 1 then
			__ov = byteArray.read_binary()
			self.payload = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.payload = {2, __ov}
		elseif __tag == 3 then
			__ov = benchLeaf()
			__ov:decode(byteArray)
			self.payload = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.tip = byteArray.read_string()
end

function tBenchOneof_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(57)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchOneof = tBenchOneof
M.tBenchOneof_mt = tBenchOneof_mt
end

do
local tBenchNested_mt = {}
tBenchNested_mt.__index = tBenchNested_mt

local function tBenchNested()
	return setmetatable({
		msgId = 58,
		root = {},      -- 单条记录
		contact = {},   -- 另一模块的单条记录
		leaf = {},      -- 第三模块的单条记录
		children = {},  -- 记录列表
		contacts = {},  -- 记录列表
	}, tBenchNested_mt)
end

function tBenchNested_mt:encode(byteArray)
	if self.root and next(self.root) then
		byteArray.write_uint8(1)
		byteArray = self.root:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.contact and next(self.contact) then
		byteArray.write_uint8(1)
		byteArray = self.contact:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.leaf and next(self.leaf) then
		byteArray.write_uint8(1)
		byteArray = self.leaf:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_uint16(#(self.children))
	for _, v in ipairs(self.children) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.contacts))
	for _, v in ipairs(self.contacts) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function tBenchNested_mt:decode(byteArray)
	local isNilroot = byteArray.read_uint8()
	if isNilroot > 0 then
		self.root = benchLeaf()
		self.root:decode(byteArray)
	else
		self.root = {}
	end
	local isNilcontact = byteArray.read_uint8()
	if isNilcontact > 0 then
		self.contact = phoneNumber()
		self.contact:decode(byteArray)
	else
		self.contact = {}
	end
	local isNilleaf = byteArray.read_uint8()
	if isNilleaf > 0 then
		self.leaf = comboLeaf()
		self.leaf:decode(byteArray)
	else
		self.leaf = {}
	end
	local cntOfchildren = byteArray.read_uint16()
	self.children = {}
	for i = 1, cntOfchildren do
		local temp = benchLeaf()
			temp:decode(byteArray)
		self.children[i] = temp
	end
	local cntOfcontacts = byteArray.read_uint16()
	self.contacts = {}
	for i = 1, cntOfcontacts do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.contacts[i] = temp
	end
end

function tBenchNested_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(58)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchNested = tBenchNested
M.tBenchNested_mt = tBenchNested_mt
end

do
local tBenchHeavy_mt = {}
tBenchHeavy_mt.__index = tBenchHeavy_mt

-- 所有类别混在一个协议里，是基准测试的主载荷
local function tBenchHeavy()
	return setmetatable({
		msgId = 59,
		seq = 0,       -- 序号
		title = "",    -- 标题
		root = {},     -- 单条记录
		items = {},    -- 记录列表
		scores = {},   -- 标量列表
		labels = {},   -- 字符串列表
		chunks = {},   -- binary 列表
		attrs = nil,   -- string -> int32
		rev = nil,     -- int32 -> string
		lookup = nil,  -- string -> 记录
		phones = nil,  -- string -> 记录
		reward = nil,  -- 奖励 [1=gold, 2=coupon, 3=leaf, 4=phone]
		meta = nil,    -- 元信息 [1=code, 2=note]
		payload = "",  -- 大块二进制
		extras = {},   -- 记录列表（2_combo 的叶子）
	}, tBenchHeavy_mt)
end

function tBenchHeavy_mt:encode(byteArray)
	byteArray.write_int32(self.seq)
	byteArray.write_string(self.title)
	if self.root and next(self.root) then
		byteArray.write_uint8(1)
		byteArray = self.root:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_uint16(#(self.items))
	for _, v in ipairs(self.items) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.scores))
	byteArray.write_int32_list(self.scores)
	byteArray.write_uint16(#(self.labels))
	for _, v in ipairs(self.labels) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.chunks))
	for _, v in ipairs(self.chunks) do
		byteArray.write_binary(v)
	end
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
		local __map = self.rev or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.rev[__k])
		end
	end
	do
		local __map = self.lookup or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.lookup[__k]:encode(byteArray)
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
	if not self.reward then
		byteArray.write_uint8(0)
	else
		if self.reward[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.reward[2])
		elseif self.reward[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.reward[2])
		elseif self.reward[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.reward[2]:encode(byteArray)
		elseif self.reward[1] == 4 then
			byteArray.write_uint8(4)
			byteArray = self.reward[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	if not self.meta then
		byteArray.write_uint8(0)
	else
		if self.meta[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.meta[2])
		elseif self.meta[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.meta[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_binary(self.payload)
	byteArray.write_uint16(#(self.extras))
	for _, v in ipairs(self.extras) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function tBenchHeavy_mt:decode(byteArray)
	self.seq = byteArray.read_int32()
	self.title = byteArray.read_string()
	local isNilroot = byteArray.read_uint8()
	if isNilroot > 0 then
		self.root = benchLeaf()
		self.root:decode(byteArray)
	else
		self.root = {}
	end
	local cntOfitems = byteArray.read_uint16()
	self.items = {}
	for i = 1, cntOfitems do
		local temp = benchLeaf()
			temp:decode(byteArray)
		self.items[i] = temp
	end
	local cntOfscores = byteArray.read_uint16()
	self.scores = byteArray.read_int32_list(cntOfscores)
	local cntOflabels = byteArray.read_uint16()
	self.labels = {}
	for i = 1, cntOflabels do
		self.labels[i] = byteArray.read_string()
	end
	local cntOfchunks = byteArray.read_uint16()
	self.chunks = {}
	for i = 1, cntOfchunks do
		self.chunks[i] = byteArray.read_binary()
	end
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
		self.rev = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = benchLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.lookup = __map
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
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.reward = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.reward = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.reward = {2, __ov}
		elseif __tag == 3 then
			__ov = benchLeaf()
			__ov:decode(byteArray)
			self.reward = {3, __ov}
		elseif __tag == 4 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.reward = {4, __ov}
		else
			error("invalid oneof tag")
		end
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.meta = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.meta = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.meta = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.payload = byteArray.read_binary()
	local cntOfextras = byteArray.read_uint16()
	self.extras = {}
	for i = 1, cntOfextras do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.extras[i] = temp
	end
end

function tBenchHeavy_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(59)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tBenchHeavy = tBenchHeavy
M.tBenchHeavy_mt = tBenchHeavy_mt
end

return M
