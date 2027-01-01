-- genProto 自动生成, 请勿手动修改 | 内容指纹 6a4b2b6e
-- 模块 2_combo -> pbCombo：本文件由 genProto 按 mpdf 模块拆分生成
local M = {}

do
local comboLeaf_mt = {}
comboLeaf_mt.__index = comboLeaf_mt

-- 最底层的叶子记录，被 list / map / oneof 到处嵌套引用
local function comboLeaf()
	return setmetatable({
		msgId = 41,
		id = 0,    -- 叶节点编号
		tag = "",  -- 叶节点标签
	}, comboLeaf_mt)
end

function comboLeaf_mt:encode(byteArray)
	byteArray.write_int32(self.id)
	byteArray.write_string(self.tag)
	return byteArray
end

function comboLeaf_mt:decode(byteArray)
	self.id = byteArray.read_int32()
	self.tag = byteArray.read_string()
end

function comboLeaf_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(41)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.comboLeaf = comboLeaf
M.comboLeaf_mt = comboLeaf_mt
end

do
local comboNode_mt = {}
comboNode_mt.__index = comboNode_mt

-- 中间层节点：单条记录 + 记录列表 + 标量 map 混排
local function comboNode()
	return setmetatable({
		msgId = 42,
		head = {},    -- 头结点
		leaves = {},  -- 子叶列表
		index = nil,  -- 名称 -> 序号
	}, comboNode_mt)
end

function comboNode_mt:encode(byteArray)
	if self.head and next(self.head) then
		byteArray.write_uint8(1)
		byteArray = self.head:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_uint16(#(self.leaves))
	for _, v in ipairs(self.leaves) do
		byteArray = v:encode(byteArray)
	end
	do
		local __map = self.index or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.index[__k])
		end
	end
	return byteArray
end

function comboNode_mt:decode(byteArray)
	local isNilhead = byteArray.read_uint8()
	if isNilhead > 0 then
		self.head = comboLeaf()
		self.head:decode(byteArray)
	else
		self.head = {}
	end
	local cntOfleaves = byteArray.read_uint16()
	self.leaves = {}
	for i = 1, cntOfleaves do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.leaves[i] = temp
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.index = __map
	end
end

function comboNode_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(42)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.comboNode = comboNode
M.comboNode_mt = comboNode_mt
end

do
local comboWrap_mt = {}
comboWrap_mt.__index = comboWrap_mt

-- 再包一层：记录里套记录，验证多层嵌套的编解码顺序
local function comboWrap()
	return setmetatable({
		msgId = 43,
		name = "",  -- 包装名
		node = {},  -- 内层节点
		rev = nil,  -- 序号 -> 名称（与 node.index 反向）
	}, comboWrap_mt)
end

function comboWrap_mt:encode(byteArray)
	byteArray.write_string(self.name)
	if self.node and next(self.node) then
		byteArray.write_uint8(1)
		byteArray = self.node:encode(byteArray)
	else
		byteArray.write_uint8(0)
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
	return byteArray
end

function comboWrap_mt:decode(byteArray)
	self.name = byteArray.read_string()
	local isNilnode = byteArray.read_uint8()
	if isNilnode > 0 then
		self.node = comboNode()
		self.node:decode(byteArray)
	else
		self.node = {}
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
end

function comboWrap_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(43)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.comboWrap = comboWrap
M.comboWrap_mt = comboWrap_mt
end

do
local tMapMatrix_mt = {}
tMapMatrix_mt.__index = tMapMatrix_mt

-- 八种标量键值组合 + 两种 record 值，验证 map 编解码对 key/value 类型都成立
local function tMapMatrix()
	return setmetatable({
		msgId = 44,
		s_i = nil,     -- string -> int32
		i_s = nil,     -- int32 -> string
		s_s = nil,     -- string -> string
		i_i = nil,     -- int32 -> int32
		i64_i = nil,   -- int64 -> int32
		u_s = nil,     -- uint32 -> string
		s_b = nil,     -- string -> binary
		i_b = nil,     -- int32 -> binary
		s_rec = nil,   -- string -> record（0_test 的）
		i_leaf = nil,  -- int32 -> record（本文件的）
	}, tMapMatrix_mt)
end

function tMapMatrix_mt:encode(byteArray)
	do
		local __map = self.s_i or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.s_i[__k])
		end
	end
	do
		local __map = self.i_s or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.i_s[__k])
		end
	end
	do
		local __map = self.s_s or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_string(self.s_s[__k])
		end
	end
	do
		local __map = self.i_i or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_int32(self.i_i[__k])
		end
	end
	do
		local __map = self.i64_i or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int64(__k)
			byteArray.write_int32(self.i64_i[__k])
		end
	end
	do
		local __map = self.u_s or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_uint32(__k)
			byteArray.write_string(self.u_s[__k])
		end
	end
	do
		local __map = self.s_b or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_binary(self.s_b[__k])
		end
	end
	do
		local __map = self.i_b or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_binary(self.i_b[__k])
		end
	end
	do
		local __map = self.s_rec or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.s_rec[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.i_leaf or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray = self.i_leaf[__k]:encode(byteArray)
		end
	end
	return byteArray
end

function tMapMatrix_mt:decode(byteArray)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.s_i = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.i_s = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.s_s = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.i_i = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int64()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.i64_i = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_uint32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.u_s = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.s_b = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.i_b = __map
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
		self.s_rec = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = comboLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.i_leaf = __map
	end
end

function tMapMatrix_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(44)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tMapMatrix = tMapMatrix
M.tMapMatrix_mt = tMapMatrix_mt
end

do
local tListMatrix_mt = {}
tListMatrix_mt.__index = tListMatrix_mt

-- 每种元素类型一个字段，含标量 / 字符串 / binary / record
local function tListMatrix()
	return setmetatable({
		msgId = 45,
		lb = {},       -- bool 列表
		li8 = {},      -- int8 列表
		lu8 = {},      -- uint8 列表
		li16 = {},     -- int16 列表
		lu16 = {},     -- uint16 列表
		li32 = {},     -- int32 列表
		lu32 = {},     -- uint32 列表
		li64 = {},     -- int64 列表
		lu64 = {},     -- uint64 列表
		lint = {},     -- 变长整数列表
		lnum = {},     -- number 列表
		lflt = {},     -- 单精度列表
		ldbl = {},     -- 双精度列表
		lstr = {},     -- 字符串列表
		lbin = {},     -- binary 列表
		luni = {},     -- record 列表（0_test 的 union）
		lph = {},      -- record 列表
		lleaf = {},    -- record 列表（本文件的）
		lnode = {},    -- 列表元素本身是复合记录
		lli32_1 = {},  -- 同类型第 1 组
		lli32_2 = {},  -- 同类型第 2 组
		lli32_3 = {},  -- 同类型第 3 组
		lmap_1 = nil,  -- 同名 map 第 1 组
		lmap_2 = nil,  -- 同名 map 第 2 组
		lmap_3 = nil,  -- 同名 map 第 3 组
	}, tListMatrix_mt)
end

function tListMatrix_mt:encode(byteArray)
	byteArray.write_uint16(#(self.lb))
	byteArray.write_bool_list(self.lb)
	byteArray.write_uint16(#(self.li8))
	byteArray.write_int8_list(self.li8)
	byteArray.write_uint16(#(self.lu8))
	byteArray.write_uint8_list(self.lu8)
	byteArray.write_uint16(#(self.li16))
	byteArray.write_int16_list(self.li16)
	byteArray.write_uint16(#(self.lu16))
	byteArray.write_uint16_list(self.lu16)
	byteArray.write_uint16(#(self.li32))
	byteArray.write_int32_list(self.li32)
	byteArray.write_uint16(#(self.lu32))
	byteArray.write_uint32_list(self.lu32)
	byteArray.write_uint16(#(self.li64))
	byteArray.write_int64_list(self.li64)
	byteArray.write_uint16(#(self.lu64))
	byteArray.write_uint64_list(self.lu64)
	byteArray.write_uint16(#(self.lint))
	for _, v in ipairs(self.lint) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.lnum))
	for _, v in ipairs(self.lnum) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lflt))
	byteArray.write_float_list(self.lflt)
	byteArray.write_uint16(#(self.ldbl))
	byteArray.write_double_list(self.ldbl)
	byteArray.write_uint16(#(self.lstr))
	for _, v in ipairs(self.lstr) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.lbin))
	for _, v in ipairs(self.lbin) do
		byteArray.write_binary(v)
	end
	byteArray.write_uint16(#(self.luni))
	for _, v in ipairs(self.luni) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lph))
	for _, v in ipairs(self.lph) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lleaf))
	for _, v in ipairs(self.lleaf) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lnode))
	for _, v in ipairs(self.lnode) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lli32_1))
	byteArray.write_int32_list(self.lli32_1)
	byteArray.write_uint16(#(self.lli32_2))
	byteArray.write_int32_list(self.lli32_2)
	byteArray.write_uint16(#(self.lli32_3))
	byteArray.write_int32_list(self.lli32_3)
	do
		local __map = self.lmap_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.lmap_1[__k])
		end
	end
	do
		local __map = self.lmap_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.lmap_2[__k])
		end
	end
	do
		local __map = self.lmap_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.lmap_3[__k])
		end
	end
	return byteArray
end

function tListMatrix_mt:decode(byteArray)
	local cntOflb = byteArray.read_uint16()
	self.lb = byteArray.read_bool_list(cntOflb)
	local cntOfli8 = byteArray.read_uint16()
	self.li8 = byteArray.read_int8_list(cntOfli8)
	local cntOflu8 = byteArray.read_uint16()
	self.lu8 = byteArray.read_uint8_list(cntOflu8)
	local cntOfli16 = byteArray.read_uint16()
	self.li16 = byteArray.read_int16_list(cntOfli16)
	local cntOflu16 = byteArray.read_uint16()
	self.lu16 = byteArray.read_uint16_list(cntOflu16)
	local cntOfli32 = byteArray.read_uint16()
	self.li32 = byteArray.read_int32_list(cntOfli32)
	local cntOflu32 = byteArray.read_uint16()
	self.lu32 = byteArray.read_uint32_list(cntOflu32)
	local cntOfli64 = byteArray.read_uint16()
	self.li64 = byteArray.read_int64_list(cntOfli64)
	local cntOflu64 = byteArray.read_uint16()
	self.lu64 = byteArray.read_uint64_list(cntOflu64)
	local cntOflint = byteArray.read_uint16()
	self.lint = {}
	for i = 1, cntOflint do
		self.lint[i] = byteArray.read_integer()
	end
	local cntOflnum = byteArray.read_uint16()
	self.lnum = {}
	for i = 1, cntOflnum do
		self.lnum[i] = byteArray.read_number()
	end
	local cntOflflt = byteArray.read_uint16()
	self.lflt = byteArray.read_float_list(cntOflflt)
	local cntOfldbl = byteArray.read_uint16()
	self.ldbl = byteArray.read_double_list(cntOfldbl)
	local cntOflstr = byteArray.read_uint16()
	self.lstr = {}
	for i = 1, cntOflstr do
		self.lstr[i] = byteArray.read_string()
	end
	local cntOflbin = byteArray.read_uint16()
	self.lbin = {}
	for i = 1, cntOflbin do
		self.lbin[i] = byteArray.read_binary()
	end
	local cntOfluni = byteArray.read_uint16()
	self.luni = {}
	for i = 1, cntOfluni do
		local temp = union()
			temp:decode(byteArray)
		self.luni[i] = temp
	end
	local cntOflph = byteArray.read_uint16()
	self.lph = {}
	for i = 1, cntOflph do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.lph[i] = temp
	end
	local cntOflleaf = byteArray.read_uint16()
	self.lleaf = {}
	for i = 1, cntOflleaf do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.lleaf[i] = temp
	end
	local cntOflnode = byteArray.read_uint16()
	self.lnode = {}
	for i = 1, cntOflnode do
		local temp = comboNode()
			temp:decode(byteArray)
		self.lnode[i] = temp
	end
	local cntOflli32_1 = byteArray.read_uint16()
	self.lli32_1 = byteArray.read_int32_list(cntOflli32_1)
	local cntOflli32_2 = byteArray.read_uint16()
	self.lli32_2 = byteArray.read_int32_list(cntOflli32_2)
	local cntOflli32_3 = byteArray.read_uint16()
	self.lli32_3 = byteArray.read_int32_list(cntOflli32_3)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.lmap_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.lmap_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.lmap_3 = __map
	end
end

function tListMatrix_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(45)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tListMatrix = tListMatrix
M.tListMatrix_mt = tListMatrix_mt
end

do
local tOneofMatrix_mt = {}
tOneofMatrix_mt.__index = tOneofMatrix_mt

-- 9 种分支类型共用一个 oneof，验证 tag 派发和未选中分支不占字节
local function tOneofMatrix()
	return setmetatable({
		msgId = 46,
		payload = nil,  -- 载荷：9 个分支里最多一个有效 [1=flag, 2=num, 3=text, 4=raw, 5=phone, 6=leaf, 7=node, 8=ids, 9=tags]
	}, tOneofMatrix_mt)
end

function tOneofMatrix_mt:encode(byteArray)
	if not self.payload then
		byteArray.write_uint8(0)
	else
		if self.payload[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_bool(self.payload[2])
		elseif self.payload[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_int32(self.payload[2])
		elseif self.payload[1] == 3 then
			byteArray.write_uint8(3)
			byteArray.write_string(self.payload[2])
		elseif self.payload[1] == 4 then
			byteArray.write_uint8(4)
			byteArray.write_binary(self.payload[2])
		elseif self.payload[1] == 5 then
			byteArray.write_uint8(5)
			byteArray = self.payload[2]:encode(byteArray)
		elseif self.payload[1] == 6 then
			byteArray.write_uint8(6)
			byteArray = self.payload[2]:encode(byteArray)
		elseif self.payload[1] == 7 then
			byteArray.write_uint8(7)
			byteArray = self.payload[2]:encode(byteArray)
		elseif self.payload[1] == 8 then
			byteArray.write_uint8(8)
			byteArray.write_uint16(#(self.payload[2]))
			byteArray.write_int32_list(self.payload[2])
		elseif self.payload[1] == 9 then
			byteArray.write_uint8(9)
			byteArray.write_uint16(#(self.payload[2]))
			for _, __v in ipairs(self.payload[2]) do
				byteArray.write_string(__v)
			end
		else
			error("invalid oneof")
		end
	end
	return byteArray
end

function tOneofMatrix_mt:decode(byteArray)
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.payload = nil
		elseif __tag == 1 then
			__ov = byteArray.read_bool()
			self.payload = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_int32()
			self.payload = {2, __ov}
		elseif __tag == 3 then
			__ov = byteArray.read_string()
			self.payload = {3, __ov}
		elseif __tag == 4 then
			__ov = byteArray.read_binary()
			self.payload = {4, __ov}
		elseif __tag == 5 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.payload = {5, __ov}
		elseif __tag == 6 then
			__ov = comboLeaf()
			__ov:decode(byteArray)
			self.payload = {6, __ov}
		elseif __tag == 7 then
			__ov = comboNode()
			__ov:decode(byteArray)
			self.payload = {7, __ov}
		elseif __tag == 8 then
			do
				local __cnt = byteArray.read_uint16()
				__ov = byteArray.read_int32_list(__cnt)
			end
			self.payload = {8, __ov}
		elseif __tag == 9 then
			do
				local __cnt = byteArray.read_uint16()
				local __arr = {}
				for __i = 1, __cnt do __arr[__i] = byteArray.read_string() end
				__ov = __arr
			end
			self.payload = {9, __ov}
		else
			error("invalid oneof tag")
		end
	end
end

function tOneofMatrix_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(46)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tOneofMatrix = tOneofMatrix
M.tOneofMatrix_mt = tOneofMatrix_mt
end

do
local tNestDeep_mt = {}
tNestDeep_mt.__index = tNestDeep_mt

-- map 值 / record / oneof / 三条同类型列表混在一起，验证深层嵌套的偏移
local function tNestDeep()
	return setmetatable({
		msgId = 47,
		ms_leaf = nil,  -- string -> 叶记录
		wrap = {},      -- 三层记录嵌套
		nested = nil,   -- 嵌套二选一 [1=as_node, 2=as_leaf]
		lwrap_1 = {},   -- 复合记录列表第 1 组
		lwrap_2 = {},   -- 复合记录列表第 2 组
		lwrap_3 = {},   -- 复合记录列表第 3 组
	}, tNestDeep_mt)
end

function tNestDeep_mt:encode(byteArray)
	do
		local __map = self.ms_leaf or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.ms_leaf[__k]:encode(byteArray)
		end
	end
	if self.wrap and next(self.wrap) then
		byteArray.write_uint8(1)
		byteArray = self.wrap:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if not self.nested then
		byteArray.write_uint8(0)
	else
		if self.nested[1] == 1 then
			byteArray.write_uint8(1)
			byteArray = self.nested[2]:encode(byteArray)
		elseif self.nested[1] == 2 then
			byteArray.write_uint8(2)
			byteArray = self.nested[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	byteArray.write_uint16(#(self.lwrap_1))
	for _, v in ipairs(self.lwrap_1) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lwrap_2))
	for _, v in ipairs(self.lwrap_2) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lwrap_3))
	for _, v in ipairs(self.lwrap_3) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function tNestDeep_mt:decode(byteArray)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = comboLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.ms_leaf = __map
	end
	local isNilwrap = byteArray.read_uint8()
	if isNilwrap > 0 then
		self.wrap = comboWrap()
		self.wrap:decode(byteArray)
	else
		self.wrap = {}
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.nested = nil
		elseif __tag == 1 then
			__ov = comboNode()
			__ov:decode(byteArray)
			self.nested = {1, __ov}
		elseif __tag == 2 then
			__ov = comboLeaf()
			__ov:decode(byteArray)
			self.nested = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	local cntOflwrap_1 = byteArray.read_uint16()
	self.lwrap_1 = {}
	for i = 1, cntOflwrap_1 do
		local temp = comboWrap()
			temp:decode(byteArray)
		self.lwrap_1[i] = temp
	end
	local cntOflwrap_2 = byteArray.read_uint16()
	self.lwrap_2 = {}
	for i = 1, cntOflwrap_2 do
		local temp = comboWrap()
			temp:decode(byteArray)
		self.lwrap_2[i] = temp
	end
	local cntOflwrap_3 = byteArray.read_uint16()
	self.lwrap_3 = {}
	for i = 1, cntOflwrap_3 do
		local temp = comboWrap()
			temp:decode(byteArray)
		self.lwrap_3[i] = temp
	end
end

function tNestDeep_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(47)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tNestDeep = tNestDeep
M.tNestDeep_mt = tNestDeep_mt
end

do
local tInterleave_mt = {}
tInterleave_mt.__index = tInterleave_mt

-- 标量 / 字符串 / map / list / oneof 三轮交替，专门抓「临时变量跨字段复用」
local function tInterleave()
	return setmetatable({
		msgId = 48,
		n1 = 0,    -- 第一轮 int32
		s1 = "",   -- 第一轮 string
		m1 = nil,  -- 第一轮 map
		l1 = {},   -- 第一轮 list
		o1 = nil,  -- 第一轮 oneof [1=a, 2=b]
		n2 = 0,    -- 第二轮 int32
		s2 = "",   -- 第二轮 string
		m2 = nil,  -- 第二轮 map
		l2 = {},   -- 第二轮 list
		o2 = nil,  -- 第二轮 oneof（与 o1 分支同名） [1=a, 2=b]
		n3 = 0,    -- 第三轮 int32
		s3 = "",   -- 第三轮 string
		m3 = nil,  -- 第三轮 map
		l3 = {},   -- 第三轮 list
		o3 = nil,  -- 第三轮 oneof [1=a, 2=b]
		b1 = "",   -- binary 第 1 组
		b2 = "",   -- binary 第 2 组
		b3 = "",   -- binary 第 3 组
	}, tInterleave_mt)
end

function tInterleave_mt:encode(byteArray)
	byteArray.write_int32(self.n1)
	byteArray.write_string(self.s1)
	do
		local __map = self.m1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.m1[__k])
		end
	end
	byteArray.write_uint16(#(self.l1))
	byteArray.write_int32_list(self.l1)
	if not self.o1 then
		byteArray.write_uint8(0)
	else
		if self.o1[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.o1[2])
		elseif self.o1[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.o1[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.n2)
	byteArray.write_string(self.s2)
	do
		local __map = self.m2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.m2[__k])
		end
	end
	byteArray.write_uint16(#(self.l2))
	byteArray.write_int32_list(self.l2)
	if not self.o2 then
		byteArray.write_uint8(0)
	else
		if self.o2[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.o2[2])
		elseif self.o2[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.o2[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.n3)
	byteArray.write_string(self.s3)
	do
		local __map = self.m3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.m3[__k])
		end
	end
	byteArray.write_uint16(#(self.l3))
	byteArray.write_int32_list(self.l3)
	if not self.o3 then
		byteArray.write_uint8(0)
	else
		if self.o3[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.o3[2])
		elseif self.o3[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.o3[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_binary(self.b1)
	byteArray.write_binary(self.b2)
	byteArray.write_binary(self.b3)
	return byteArray
end

function tInterleave_mt:decode(byteArray)
	self.n1 = byteArray.read_int32()
	self.s1 = byteArray.read_string()
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.m1 = __map
	end
	local cntOfl1 = byteArray.read_uint16()
	self.l1 = byteArray.read_int32_list(cntOfl1)
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.o1 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.o1 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.o1 = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.n2 = byteArray.read_int32()
	self.s2 = byteArray.read_string()
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.m2 = __map
	end
	local cntOfl2 = byteArray.read_uint16()
	self.l2 = byteArray.read_int32_list(cntOfl2)
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.o2 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.o2 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.o2 = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.n3 = byteArray.read_int32()
	self.s3 = byteArray.read_string()
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.m3 = __map
	end
	local cntOfl3 = byteArray.read_uint16()
	self.l3 = byteArray.read_int32_list(cntOfl3)
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.o3 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.o3 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.o3 = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.b1 = byteArray.read_binary()
	self.b2 = byteArray.read_binary()
	self.b3 = byteArray.read_binary()
end

function tInterleave_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(48)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tInterleave = tInterleave
M.tInterleave_mt = tInterleave_mt
end

do
local tMultiOneof_mt = {}
tMultiOneof_mt.__index = tMultiOneof_mt

-- 相邻 oneof 中间夹标量，验证 OneofTag 与各分支临时变量在多个 oneof 之间不串
local function tMultiOneof()
	return setmetatable({
		msgId = 49,
		a = nil,  -- 1 号 oneof [1=x, 2=y]
		g1 = 0,   -- 分隔标量
		b = nil,  -- 2 号 oneof，多一个 binary 分支 [1=x, 2=y, 3=z]
		g2 = 0,   -- 分隔标量
		c = nil,  -- 3 号 oneof，含 record 分支 [1=x, 2=p]
		g3 = 0,   -- 分隔标量
		d = nil,  -- 4 号 oneof，含 record 与列表分支 [1=l, 2=ids]
		g4 = 0,   -- 分隔标量
		e = nil,  -- 5 号 oneof [1=s, 2=x]
	}, tMultiOneof_mt)
end

function tMultiOneof_mt:encode(byteArray)
	if not self.a then
		byteArray.write_uint8(0)
	else
		if self.a[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.a[2])
		elseif self.a[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.a[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.g1)
	if not self.b then
		byteArray.write_uint8(0)
	else
		if self.b[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.b[2])
		elseif self.b[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.b[2])
		elseif self.b[1] == 3 then
			byteArray.write_uint8(3)
			byteArray.write_binary(self.b[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.g2)
	if not self.c then
		byteArray.write_uint8(0)
	else
		if self.c[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.c[2])
		elseif self.c[1] == 2 then
			byteArray.write_uint8(2)
			byteArray = self.c[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.g3)
	if not self.d then
		byteArray.write_uint8(0)
	else
		if self.d[1] == 1 then
			byteArray.write_uint8(1)
			byteArray = self.d[2]:encode(byteArray)
		elseif self.d[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_uint16(#(self.d[2]))
			byteArray.write_int32_list(self.d[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.g4)
	if not self.e then
		byteArray.write_uint8(0)
	else
		if self.e[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_string(self.e[2])
		elseif self.e[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_int32(self.e[2])
		else
			error("invalid oneof")
		end
	end
	return byteArray
end

function tMultiOneof_mt:decode(byteArray)
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.a = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.a = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.a = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.g1 = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.b = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.b = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.b = {2, __ov}
		elseif __tag == 3 then
			__ov = byteArray.read_binary()
			self.b = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.g2 = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.c = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.c = {1, __ov}
		elseif __tag == 2 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.c = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.g3 = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.d = nil
		elseif __tag == 1 then
			__ov = comboLeaf()
			__ov:decode(byteArray)
			self.d = {1, __ov}
		elseif __tag == 2 then
			do
				local __cnt = byteArray.read_uint16()
				__ov = byteArray.read_int32_list(__cnt)
			end
			self.d = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.g4 = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.e = nil
		elseif __tag == 1 then
			__ov = byteArray.read_string()
			self.e = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_int32()
			self.e = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
end

function tMultiOneof_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(49)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tMultiOneof = tMultiOneof
M.tMultiOneof_mt = tMultiOneof_mt
end

do
local tEmptyEdge_mt = {}
tEmptyEdge_mt.__index = tEmptyEdge_mt

-- 全部留空时的编码，验证长度前缀写 0 而不是跳过
local function tEmptyEdge()
	return setmetatable({
		msgId = 50,
		empty_map = nil,   -- 空 map
		empty_list = {},   -- 空 int32 列表
		empty_strs = {},   -- 空字符串列表
		empty_bin = "",    -- 空 binary
		empty_str = "",    -- 空字符串
		none = nil,        -- 未选中的 oneof [1=x, 2=y]
		empty_phone = {},  -- 全默认值的 record
		empty_leaf = {},   -- 全默认值的 record
	}, tEmptyEdge_mt)
end

function tEmptyEdge_mt:encode(byteArray)
	do
		local __map = self.empty_map or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.empty_map[__k])
		end
	end
	byteArray.write_uint16(#(self.empty_list))
	byteArray.write_int32_list(self.empty_list)
	byteArray.write_uint16(#(self.empty_strs))
	for _, v in ipairs(self.empty_strs) do
		byteArray.write_string(v)
	end
	byteArray.write_binary(self.empty_bin)
	byteArray.write_string(self.empty_str)
	if not self.none then
		byteArray.write_uint8(0)
	else
		if self.none[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.none[2])
		elseif self.none[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.none[2])
		else
			error("invalid oneof")
		end
	end
	if self.empty_phone and next(self.empty_phone) then
		byteArray.write_uint8(1)
		byteArray = self.empty_phone:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.empty_leaf and next(self.empty_leaf) then
		byteArray.write_uint8(1)
		byteArray = self.empty_leaf:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	return byteArray
end

function tEmptyEdge_mt:decode(byteArray)
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.empty_map = __map
	end
	local cntOfempty_list = byteArray.read_uint16()
	self.empty_list = byteArray.read_int32_list(cntOfempty_list)
	local cntOfempty_strs = byteArray.read_uint16()
	self.empty_strs = {}
	for i = 1, cntOfempty_strs do
		self.empty_strs[i] = byteArray.read_string()
	end
	self.empty_bin = byteArray.read_binary()
	self.empty_str = byteArray.read_string()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.none = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.none = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.none = {2, __ov}
		else
			error("invalid oneof tag")
		end
	end
	local isNilempty_phone = byteArray.read_uint8()
	if isNilempty_phone > 0 then
		self.empty_phone = phoneNumber()
		self.empty_phone:decode(byteArray)
	else
		self.empty_phone = {}
	end
	local isNilempty_leaf = byteArray.read_uint8()
	if isNilempty_leaf > 0 then
		self.empty_leaf = comboLeaf()
		self.empty_leaf:decode(byteArray)
	else
		self.empty_leaf = {}
	end
end

function tEmptyEdge_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(50)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tEmptyEdge = tEmptyEdge
M.tEmptyEdge_mt = tEmptyEdge_mt
end

do
local tScalarRun_mt = {}
tScalarRun_mt.__index = tScalarRun_mt

-- 三组同类型字段挨在一起，验证同名类型的临时变量按组递增
local function tScalarRun()
	return setmetatable({
		msgId = 51,
		a1 = 0,    -- int32 第 1 组
		a2 = 0,    -- int32 第 2 组
		a3 = 0,    -- int32 第 3 组
		b1 = "",   -- string 第 1 组
		b2 = "",   -- string 第 2 组
		b3 = "",   -- string 第 3 组
		c1 = nil,  -- map 第 1 组
		c2 = nil,  -- map 第 2 组
		c3 = nil,  -- map 第 3 组
	}, tScalarRun_mt)
end

function tScalarRun_mt:encode(byteArray)
	byteArray.write_int32(self.a1)
	byteArray.write_int32(self.a2)
	byteArray.write_int32(self.a3)
	byteArray.write_string(self.b1)
	byteArray.write_string(self.b2)
	byteArray.write_string(self.b3)
	do
		local __map = self.c1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.c1[__k])
		end
	end
	do
		local __map = self.c2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.c2[__k])
		end
	end
	do
		local __map = self.c3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.c3[__k])
		end
	end
	return byteArray
end

function tScalarRun_mt:decode(byteArray)
	self.a1 = byteArray.read_int32()
	self.a2 = byteArray.read_int32()
	self.a3 = byteArray.read_int32()
	self.b1 = byteArray.read_string()
	self.b2 = byteArray.read_string()
	self.b3 = byteArray.read_string()
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.c1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.c2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.c3 = __map
	end
end

function tScalarRun_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(51)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tScalarRun = tScalarRun
M.tScalarRun_mt = tScalarRun_mt
end

do
local tRepeatAll_mt = {}
tRepeatAll_mt.__index = tRepeatAll_mt

-- --- [TEST-VAR] tRepeatAll - 必须放在本文件最后 ------------------------------
-- 同一个协议里每种类型至少出现 3 次（相邻 + 隔开），专门压生成代码的索引计数器：
-- Len1/Len2…、LeftBin3/4…、V1/V2…、MapBin…
-- 下面的分组注释就是这些字段的说明：每组都表示「同一类型重复 N 次」。
local function tRepeatAll()
	return setmetatable({
		msgId = 52,
		b1 = false,
		b2 = false,
		b3 = false,
		i32_1 = 0,
		i32_2 = 0,
		i32_3 = 0,
		gap_a = "",   -- 分隔字段
		i32_4 = 0,
		i8_1 = 0,
		i8_2 = 0,
		u8_1 = 0,
		i8_3 = 0,
		u8_2 = 0,
		u8_3 = 0,
		i16_1 = 0,
		i16_2 = 0,
		i16_3 = 0,
		u16_1 = 0,
		gap_b = "",   -- 分隔字段
		u16_2 = 0,
		u16_3 = 0,
		i32_5 = 0,
		i32_6 = 0,
		i32_7 = 0,
		u32_1 = 0,
		u32_2 = 0,
		u32_3 = 0,
		i64_1 = 0,
		i64_2 = 0,
		gap_c = "",   -- 分隔字段
		i64_3 = 0,
		u64_1 = 0,
		u64_2 = 0,
		u64_3 = 0,
		inte_1 = 0,
		inte_2 = 0,
		inte_3 = 0,
		num_1 = 0,
		gap_d = "",   -- 分隔字段
		num_2 = 0,
		num_3 = 0,
		flt_1 = 0,
		flt_2 = 0,
		flt_3 = 0,
		dbl_1 = 0,
		dbl_2 = 0,
		dbl_3 = 0,
		str_1 = "",
		str_2 = "",
		str_3 = "",
		gap_e = 0,    -- 分隔字段
		str_4 = "",
		bin_1 = "",
		bin_2 = "",
		bin_3 = "",
		uni_1 = {},
		uni_2 = {},
		uni_3 = {},
		li32_1 = {},
		li32_2 = {},
		li32_3 = {},
		lstr_1 = {},
		gap_f = 0,    -- 分隔字段
		lstr_2 = {},
		lstr_3 = {},
		lbin_1 = {},
		lbin_2 = {},
		lbin_3 = {},
		lbool_1 = {},
		lbool_2 = {},
		lbool_3 = {},
		lint_1 = {},
		lint_2 = {},
		lint_3 = {},
		lnum_1 = {},
		lnum_2 = {},
		lnum_3 = {},
		lph_1 = {},
		lph_2 = {},
		gap_g = "",   -- 分隔字段
		lph_3 = {},
		lleaf_1 = {},
		lleaf_2 = {},
		lleaf_3 = {},
		ms_i_1 = nil,
		ms_i_2 = nil,
		ms_i_3 = nil,
		mi_s_1 = nil,
		gap_h = 0,    -- 分隔字段
		mi_s_2 = nil,
		mi_s_3 = nil,
		ms_s_1 = nil,
		ms_s_2 = nil,
		ms_s_3 = nil,
		mi_i_1 = nil,
		mi_i_2 = nil,
		mi_i_3 = nil,
		ms_b_1 = nil,
		ms_b_2 = nil,
		ms_b_3 = nil,
		mi_b_1 = nil,
		mi_b_2 = nil,
		mi_b_3 = nil,
		ms_p_1 = nil,
		ms_p_2 = nil,
		ms_p_3 = nil,
		mi_l_1 = nil,
		mi_l_2 = nil,
		mi_l_3 = nil,
		pick1 = nil,  -- 注释pick1 [1=gold, 2=coupon, 3=voucher]
		gap_i = 0,    -- 分隔字段
		pick2 = nil,  -- 奖励二（与 pick1 分支名重复） [1=gold, 2=coupon, 3=phone]
		gap_j = "",   -- 分隔字段
		pick3 = nil,  -- 奖励三 [1=gold, 2=leaf, 3=ids]
		ph_1 = {},
		ph_2 = {},
		gap_k = "",   -- 分隔字段
		ph_3 = {},
		leaf_1 = {},
		leaf_2 = {},
		leaf_3 = {},
		node_1 = {},
		node_2 = {},
		node_3 = {},
		wrap_1 = {},
		wrap_2 = {},
		wrap_3 = {},
	}, tRepeatAll_mt)
end

function tRepeatAll_mt:encode(byteArray)
	byteArray.write_bool(self.b1)
	byteArray.write_bool(self.b2)
	byteArray.write_bool(self.b3)
	byteArray.write_int32(self.i32_1)
	byteArray.write_int32(self.i32_2)
	byteArray.write_int32(self.i32_3)
	byteArray.write_string(self.gap_a)
	byteArray.write_int32(self.i32_4)
	byteArray.write_int8(self.i8_1)
	byteArray.write_int8(self.i8_2)
	byteArray.write_uint8(self.u8_1)
	byteArray.write_int8(self.i8_3)
	byteArray.write_uint8(self.u8_2)
	byteArray.write_uint8(self.u8_3)
	byteArray.write_int16(self.i16_1)
	byteArray.write_int16(self.i16_2)
	byteArray.write_int16(self.i16_3)
	byteArray.write_uint16(self.u16_1)
	byteArray.write_string(self.gap_b)
	byteArray.write_uint16(self.u16_2)
	byteArray.write_uint16(self.u16_3)
	byteArray.write_int32(self.i32_5)
	byteArray.write_int32(self.i32_6)
	byteArray.write_int32(self.i32_7)
	byteArray.write_uint32(self.u32_1)
	byteArray.write_uint32(self.u32_2)
	byteArray.write_uint32(self.u32_3)
	byteArray.write_int64(self.i64_1)
	byteArray.write_int64(self.i64_2)
	byteArray.write_string(self.gap_c)
	byteArray.write_int64(self.i64_3)
	byteArray.write_uint64(self.u64_1)
	byteArray.write_uint64(self.u64_2)
	byteArray.write_uint64(self.u64_3)
	byteArray.write_integer(self.inte_1)
	byteArray.write_integer(self.inte_2)
	byteArray.write_integer(self.inte_3)
	byteArray.write_number(self.num_1)
	byteArray.write_string(self.gap_d)
	byteArray.write_number(self.num_2)
	byteArray.write_number(self.num_3)
	byteArray.write_float(self.flt_1)
	byteArray.write_float(self.flt_2)
	byteArray.write_float(self.flt_3)
	byteArray.write_double(self.dbl_1)
	byteArray.write_double(self.dbl_2)
	byteArray.write_double(self.dbl_3)
	byteArray.write_string(self.str_1)
	byteArray.write_string(self.str_2)
	byteArray.write_string(self.str_3)
	byteArray.write_int32(self.gap_e)
	byteArray.write_string(self.str_4)
	byteArray.write_binary(self.bin_1)
	byteArray.write_binary(self.bin_2)
	byteArray.write_binary(self.bin_3)
	if self.uni_1 and next(self.uni_1) then
		byteArray.write_uint8(1)
		byteArray = self.uni_1:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.uni_2 and next(self.uni_2) then
		byteArray.write_uint8(1)
		byteArray = self.uni_2:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.uni_3 and next(self.uni_3) then
		byteArray.write_uint8(1)
		byteArray = self.uni_3:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_uint16(#(self.li32_1))
	byteArray.write_int32_list(self.li32_1)
	byteArray.write_uint16(#(self.li32_2))
	byteArray.write_int32_list(self.li32_2)
	byteArray.write_uint16(#(self.li32_3))
	byteArray.write_int32_list(self.li32_3)
	byteArray.write_uint16(#(self.lstr_1))
	for _, v in ipairs(self.lstr_1) do
		byteArray.write_string(v)
	end
	byteArray.write_int32(self.gap_f)
	byteArray.write_uint16(#(self.lstr_2))
	for _, v in ipairs(self.lstr_2) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.lstr_3))
	for _, v in ipairs(self.lstr_3) do
		byteArray.write_string(v)
	end
	byteArray.write_uint16(#(self.lbin_1))
	for _, v in ipairs(self.lbin_1) do
		byteArray.write_binary(v)
	end
	byteArray.write_uint16(#(self.lbin_2))
	for _, v in ipairs(self.lbin_2) do
		byteArray.write_binary(v)
	end
	byteArray.write_uint16(#(self.lbin_3))
	for _, v in ipairs(self.lbin_3) do
		byteArray.write_binary(v)
	end
	byteArray.write_uint16(#(self.lbool_1))
	byteArray.write_bool_list(self.lbool_1)
	byteArray.write_uint16(#(self.lbool_2))
	byteArray.write_bool_list(self.lbool_2)
	byteArray.write_uint16(#(self.lbool_3))
	byteArray.write_bool_list(self.lbool_3)
	byteArray.write_uint16(#(self.lint_1))
	for _, v in ipairs(self.lint_1) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.lint_2))
	for _, v in ipairs(self.lint_2) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.lint_3))
	for _, v in ipairs(self.lint_3) do
		byteArray.write_integer(v)
	end
	byteArray.write_uint16(#(self.lnum_1))
	for _, v in ipairs(self.lnum_1) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnum_2))
	for _, v in ipairs(self.lnum_2) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lnum_3))
	for _, v in ipairs(self.lnum_3) do
		byteArray.write_number(v)
	end
	byteArray.write_uint16(#(self.lph_1))
	for _, v in ipairs(self.lph_1) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lph_2))
	for _, v in ipairs(self.lph_2) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_string(self.gap_g)
	byteArray.write_uint16(#(self.lph_3))
	for _, v in ipairs(self.lph_3) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lleaf_1))
	for _, v in ipairs(self.lleaf_1) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lleaf_2))
	for _, v in ipairs(self.lleaf_2) do
		byteArray = v:encode(byteArray)
	end
	byteArray.write_uint16(#(self.lleaf_3))
	for _, v in ipairs(self.lleaf_3) do
		byteArray = v:encode(byteArray)
	end
	do
		local __map = self.ms_i_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.ms_i_1[__k])
		end
	end
	do
		local __map = self.ms_i_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.ms_i_2[__k])
		end
	end
	do
		local __map = self.ms_i_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_int32(self.ms_i_3[__k])
		end
	end
	do
		local __map = self.mi_s_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.mi_s_1[__k])
		end
	end
	byteArray.write_int32(self.gap_h)
	do
		local __map = self.mi_s_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.mi_s_2[__k])
		end
	end
	do
		local __map = self.mi_s_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_string(self.mi_s_3[__k])
		end
	end
	do
		local __map = self.ms_s_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_string(self.ms_s_1[__k])
		end
	end
	do
		local __map = self.ms_s_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_string(self.ms_s_2[__k])
		end
	end
	do
		local __map = self.ms_s_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_string(self.ms_s_3[__k])
		end
	end
	do
		local __map = self.mi_i_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_int32(self.mi_i_1[__k])
		end
	end
	do
		local __map = self.mi_i_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_int32(self.mi_i_2[__k])
		end
	end
	do
		local __map = self.mi_i_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_int32(self.mi_i_3[__k])
		end
	end
	do
		local __map = self.ms_b_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_binary(self.ms_b_1[__k])
		end
	end
	do
		local __map = self.ms_b_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_binary(self.ms_b_2[__k])
		end
	end
	do
		local __map = self.ms_b_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray.write_binary(self.ms_b_3[__k])
		end
	end
	do
		local __map = self.mi_b_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_binary(self.mi_b_1[__k])
		end
	end
	do
		local __map = self.mi_b_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_binary(self.mi_b_2[__k])
		end
	end
	do
		local __map = self.mi_b_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray.write_binary(self.mi_b_3[__k])
		end
	end
	do
		local __map = self.ms_p_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.ms_p_1[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.ms_p_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.ms_p_2[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.ms_p_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_string(__k)
			byteArray = self.ms_p_3[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.mi_l_1 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray = self.mi_l_1[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.mi_l_2 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray = self.mi_l_2[__k]:encode(byteArray)
		end
	end
	do
		local __map = self.mi_l_3 or {}
		local __keys = {}
		local __n = 0
		for __k in pairs(__map) do __n = __n + 1; __keys[__n] = __k end
		byteArray.write_uint16(__n)
		for __i = 1, __n do
			local __k = __keys[__i]
			byteArray.write_int32(__k)
			byteArray = self.mi_l_3[__k]:encode(byteArray)
		end
	end
	if not self.pick1 then
		byteArray.write_uint8(0)
	else
		if self.pick1[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.pick1[2])
		elseif self.pick1[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.pick1[2])
		elseif self.pick1[1] == 3 then
			byteArray.write_uint8(3)
			byteArray.write_binary(self.pick1[2])
		else
			error("invalid oneof")
		end
	end
	byteArray.write_int32(self.gap_i)
	if not self.pick2 then
		byteArray.write_uint8(0)
	else
		if self.pick2[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.pick2[2])
		elseif self.pick2[1] == 2 then
			byteArray.write_uint8(2)
			byteArray.write_string(self.pick2[2])
		elseif self.pick2[1] == 3 then
			byteArray.write_uint8(3)
			byteArray = self.pick2[2]:encode(byteArray)
		else
			error("invalid oneof")
		end
	end
	byteArray.write_string(self.gap_j)
	if not self.pick3 then
		byteArray.write_uint8(0)
	else
		if self.pick3[1] == 1 then
			byteArray.write_uint8(1)
			byteArray.write_int32(self.pick3[2])
		elseif self.pick3[1] == 2 then
			byteArray.write_uint8(2)
			byteArray = self.pick3[2]:encode(byteArray)
		elseif self.pick3[1] == 3 then
			byteArray.write_uint8(3)
			byteArray.write_uint16(#(self.pick3[2]))
			byteArray.write_int32_list(self.pick3[2])
		else
			error("invalid oneof")
		end
	end
	if self.ph_1 and next(self.ph_1) then
		byteArray.write_uint8(1)
		byteArray = self.ph_1:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.ph_2 and next(self.ph_2) then
		byteArray.write_uint8(1)
		byteArray = self.ph_2:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	byteArray.write_string(self.gap_k)
	if self.ph_3 and next(self.ph_3) then
		byteArray.write_uint8(1)
		byteArray = self.ph_3:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.leaf_1 and next(self.leaf_1) then
		byteArray.write_uint8(1)
		byteArray = self.leaf_1:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.leaf_2 and next(self.leaf_2) then
		byteArray.write_uint8(1)
		byteArray = self.leaf_2:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.leaf_3 and next(self.leaf_3) then
		byteArray.write_uint8(1)
		byteArray = self.leaf_3:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.node_1 and next(self.node_1) then
		byteArray.write_uint8(1)
		byteArray = self.node_1:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.node_2 and next(self.node_2) then
		byteArray.write_uint8(1)
		byteArray = self.node_2:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.node_3 and next(self.node_3) then
		byteArray.write_uint8(1)
		byteArray = self.node_3:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.wrap_1 and next(self.wrap_1) then
		byteArray.write_uint8(1)
		byteArray = self.wrap_1:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.wrap_2 and next(self.wrap_2) then
		byteArray.write_uint8(1)
		byteArray = self.wrap_2:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	if self.wrap_3 and next(self.wrap_3) then
		byteArray.write_uint8(1)
		byteArray = self.wrap_3:encode(byteArray)
	else
		byteArray.write_uint8(0)
	end
	return byteArray
end

function tRepeatAll_mt:decode(byteArray)
	self.b1 = byteArray.read_bool()
	self.b2 = byteArray.read_bool()
	self.b3 = byteArray.read_bool()
	self.i32_1 = byteArray.read_int32()
	self.i32_2 = byteArray.read_int32()
	self.i32_3 = byteArray.read_int32()
	self.gap_a = byteArray.read_string()
	self.i32_4 = byteArray.read_int32()
	self.i8_1 = byteArray.read_int8()
	self.i8_2 = byteArray.read_int8()
	self.u8_1 = byteArray.read_uint8()
	self.i8_3 = byteArray.read_int8()
	self.u8_2 = byteArray.read_uint8()
	self.u8_3 = byteArray.read_uint8()
	self.i16_1 = byteArray.read_int16()
	self.i16_2 = byteArray.read_int16()
	self.i16_3 = byteArray.read_int16()
	self.u16_1 = byteArray.read_uint16()
	self.gap_b = byteArray.read_string()
	self.u16_2 = byteArray.read_uint16()
	self.u16_3 = byteArray.read_uint16()
	self.i32_5 = byteArray.read_int32()
	self.i32_6 = byteArray.read_int32()
	self.i32_7 = byteArray.read_int32()
	self.u32_1 = byteArray.read_uint32()
	self.u32_2 = byteArray.read_uint32()
	self.u32_3 = byteArray.read_uint32()
	self.i64_1 = byteArray.read_int64()
	self.i64_2 = byteArray.read_int64()
	self.gap_c = byteArray.read_string()
	self.i64_3 = byteArray.read_int64()
	self.u64_1 = byteArray.read_uint64()
	self.u64_2 = byteArray.read_uint64()
	self.u64_3 = byteArray.read_uint64()
	self.inte_1 = byteArray.read_integer()
	self.inte_2 = byteArray.read_integer()
	self.inte_3 = byteArray.read_integer()
	self.num_1 = byteArray.read_number()
	self.gap_d = byteArray.read_string()
	self.num_2 = byteArray.read_number()
	self.num_3 = byteArray.read_number()
	self.flt_1 = byteArray.read_float()
	self.flt_2 = byteArray.read_float()
	self.flt_3 = byteArray.read_float()
	self.dbl_1 = byteArray.read_double()
	self.dbl_2 = byteArray.read_double()
	self.dbl_3 = byteArray.read_double()
	self.str_1 = byteArray.read_string()
	self.str_2 = byteArray.read_string()
	self.str_3 = byteArray.read_string()
	self.gap_e = byteArray.read_int32()
	self.str_4 = byteArray.read_string()
	self.bin_1 = byteArray.read_binary()
	self.bin_2 = byteArray.read_binary()
	self.bin_3 = byteArray.read_binary()
	local isNiluni_1 = byteArray.read_uint8()
	if isNiluni_1 > 0 then
		self.uni_1 = union()
		self.uni_1:decode(byteArray)
	else
		self.uni_1 = {}
	end
	local isNiluni_2 = byteArray.read_uint8()
	if isNiluni_2 > 0 then
		self.uni_2 = union()
		self.uni_2:decode(byteArray)
	else
		self.uni_2 = {}
	end
	local isNiluni_3 = byteArray.read_uint8()
	if isNiluni_3 > 0 then
		self.uni_3 = union()
		self.uni_3:decode(byteArray)
	else
		self.uni_3 = {}
	end
	local cntOfli32_1 = byteArray.read_uint16()
	self.li32_1 = byteArray.read_int32_list(cntOfli32_1)
	local cntOfli32_2 = byteArray.read_uint16()
	self.li32_2 = byteArray.read_int32_list(cntOfli32_2)
	local cntOfli32_3 = byteArray.read_uint16()
	self.li32_3 = byteArray.read_int32_list(cntOfli32_3)
	local cntOflstr_1 = byteArray.read_uint16()
	self.lstr_1 = {}
	for i = 1, cntOflstr_1 do
		self.lstr_1[i] = byteArray.read_string()
	end
	self.gap_f = byteArray.read_int32()
	local cntOflstr_2 = byteArray.read_uint16()
	self.lstr_2 = {}
	for i = 1, cntOflstr_2 do
		self.lstr_2[i] = byteArray.read_string()
	end
	local cntOflstr_3 = byteArray.read_uint16()
	self.lstr_3 = {}
	for i = 1, cntOflstr_3 do
		self.lstr_3[i] = byteArray.read_string()
	end
	local cntOflbin_1 = byteArray.read_uint16()
	self.lbin_1 = {}
	for i = 1, cntOflbin_1 do
		self.lbin_1[i] = byteArray.read_binary()
	end
	local cntOflbin_2 = byteArray.read_uint16()
	self.lbin_2 = {}
	for i = 1, cntOflbin_2 do
		self.lbin_2[i] = byteArray.read_binary()
	end
	local cntOflbin_3 = byteArray.read_uint16()
	self.lbin_3 = {}
	for i = 1, cntOflbin_3 do
		self.lbin_3[i] = byteArray.read_binary()
	end
	local cntOflbool_1 = byteArray.read_uint16()
	self.lbool_1 = byteArray.read_bool_list(cntOflbool_1)
	local cntOflbool_2 = byteArray.read_uint16()
	self.lbool_2 = byteArray.read_bool_list(cntOflbool_2)
	local cntOflbool_3 = byteArray.read_uint16()
	self.lbool_3 = byteArray.read_bool_list(cntOflbool_3)
	local cntOflint_1 = byteArray.read_uint16()
	self.lint_1 = {}
	for i = 1, cntOflint_1 do
		self.lint_1[i] = byteArray.read_integer()
	end
	local cntOflint_2 = byteArray.read_uint16()
	self.lint_2 = {}
	for i = 1, cntOflint_2 do
		self.lint_2[i] = byteArray.read_integer()
	end
	local cntOflint_3 = byteArray.read_uint16()
	self.lint_3 = {}
	for i = 1, cntOflint_3 do
		self.lint_3[i] = byteArray.read_integer()
	end
	local cntOflnum_1 = byteArray.read_uint16()
	self.lnum_1 = {}
	for i = 1, cntOflnum_1 do
		self.lnum_1[i] = byteArray.read_number()
	end
	local cntOflnum_2 = byteArray.read_uint16()
	self.lnum_2 = {}
	for i = 1, cntOflnum_2 do
		self.lnum_2[i] = byteArray.read_number()
	end
	local cntOflnum_3 = byteArray.read_uint16()
	self.lnum_3 = {}
	for i = 1, cntOflnum_3 do
		self.lnum_3[i] = byteArray.read_number()
	end
	local cntOflph_1 = byteArray.read_uint16()
	self.lph_1 = {}
	for i = 1, cntOflph_1 do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.lph_1[i] = temp
	end
	local cntOflph_2 = byteArray.read_uint16()
	self.lph_2 = {}
	for i = 1, cntOflph_2 do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.lph_2[i] = temp
	end
	self.gap_g = byteArray.read_string()
	local cntOflph_3 = byteArray.read_uint16()
	self.lph_3 = {}
	for i = 1, cntOflph_3 do
		local temp = phoneNumber()
			temp:decode(byteArray)
		self.lph_3[i] = temp
	end
	local cntOflleaf_1 = byteArray.read_uint16()
	self.lleaf_1 = {}
	for i = 1, cntOflleaf_1 do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.lleaf_1[i] = temp
	end
	local cntOflleaf_2 = byteArray.read_uint16()
	self.lleaf_2 = {}
	for i = 1, cntOflleaf_2 do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.lleaf_2[i] = temp
	end
	local cntOflleaf_3 = byteArray.read_uint16()
	self.lleaf_3 = {}
	for i = 1, cntOflleaf_3 do
		local temp = comboLeaf()
			temp:decode(byteArray)
		self.lleaf_3[i] = temp
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.ms_i_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.ms_i_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.ms_i_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.mi_s_1 = __map
	end
	self.gap_h = byteArray.read_int32()
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.mi_s_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.mi_s_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.ms_s_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.ms_s_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_string()
			__map[__k] = __v
		end
		self.ms_s_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.mi_i_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.mi_i_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_int32()
			__map[__k] = __v
		end
		self.mi_i_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.ms_b_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.ms_b_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_string()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.ms_b_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.mi_b_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.mi_b_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = byteArray.read_binary()
			__map[__k] = __v
		end
		self.mi_b_3 = __map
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
		self.ms_p_1 = __map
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
		self.ms_p_2 = __map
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
		self.ms_p_3 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = comboLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.mi_l_1 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = comboLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.mi_l_2 = __map
	end
	do
		local __cnt = byteArray.read_uint16()
		local __map = {}
		for __i = 1, __cnt do
			__k = byteArray.read_int32()
			__v = comboLeaf()
			__v:decode(byteArray)
			__map[__k] = __v
		end
		self.mi_l_3 = __map
	end
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.pick1 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.pick1 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.pick1 = {2, __ov}
		elseif __tag == 3 then
			__ov = byteArray.read_binary()
			self.pick1 = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.gap_i = byteArray.read_int32()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.pick2 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.pick2 = {1, __ov}
		elseif __tag == 2 then
			__ov = byteArray.read_string()
			self.pick2 = {2, __ov}
		elseif __tag == 3 then
			__ov = phoneNumber()
			__ov:decode(byteArray)
			self.pick2 = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	self.gap_j = byteArray.read_string()
	do
		local __tag = byteArray.read_uint8()
		if __tag == 0 then
			self.pick3 = nil
		elseif __tag == 1 then
			__ov = byteArray.read_int32()
			self.pick3 = {1, __ov}
		elseif __tag == 2 then
			__ov = comboLeaf()
			__ov:decode(byteArray)
			self.pick3 = {2, __ov}
		elseif __tag == 3 then
			do
				local __cnt = byteArray.read_uint16()
				__ov = byteArray.read_int32_list(__cnt)
			end
			self.pick3 = {3, __ov}
		else
			error("invalid oneof tag")
		end
	end
	local isNilph_1 = byteArray.read_uint8()
	if isNilph_1 > 0 then
		self.ph_1 = phoneNumber()
		self.ph_1:decode(byteArray)
	else
		self.ph_1 = {}
	end
	local isNilph_2 = byteArray.read_uint8()
	if isNilph_2 > 0 then
		self.ph_2 = phoneNumber()
		self.ph_2:decode(byteArray)
	else
		self.ph_2 = {}
	end
	self.gap_k = byteArray.read_string()
	local isNilph_3 = byteArray.read_uint8()
	if isNilph_3 > 0 then
		self.ph_3 = phoneNumber()
		self.ph_3:decode(byteArray)
	else
		self.ph_3 = {}
	end
	local isNilleaf_1 = byteArray.read_uint8()
	if isNilleaf_1 > 0 then
		self.leaf_1 = comboLeaf()
		self.leaf_1:decode(byteArray)
	else
		self.leaf_1 = {}
	end
	local isNilleaf_2 = byteArray.read_uint8()
	if isNilleaf_2 > 0 then
		self.leaf_2 = comboLeaf()
		self.leaf_2:decode(byteArray)
	else
		self.leaf_2 = {}
	end
	local isNilleaf_3 = byteArray.read_uint8()
	if isNilleaf_3 > 0 then
		self.leaf_3 = comboLeaf()
		self.leaf_3:decode(byteArray)
	else
		self.leaf_3 = {}
	end
	local isNilnode_1 = byteArray.read_uint8()
	if isNilnode_1 > 0 then
		self.node_1 = comboNode()
		self.node_1:decode(byteArray)
	else
		self.node_1 = {}
	end
	local isNilnode_2 = byteArray.read_uint8()
	if isNilnode_2 > 0 then
		self.node_2 = comboNode()
		self.node_2:decode(byteArray)
	else
		self.node_2 = {}
	end
	local isNilnode_3 = byteArray.read_uint8()
	if isNilnode_3 > 0 then
		self.node_3 = comboNode()
		self.node_3:decode(byteArray)
	else
		self.node_3 = {}
	end
	local isNilwrap_1 = byteArray.read_uint8()
	if isNilwrap_1 > 0 then
		self.wrap_1 = comboWrap()
		self.wrap_1:decode(byteArray)
	else
		self.wrap_1 = {}
	end
	local isNilwrap_2 = byteArray.read_uint8()
	if isNilwrap_2 > 0 then
		self.wrap_2 = comboWrap()
		self.wrap_2:decode(byteArray)
	else
		self.wrap_2 = {}
	end
	local isNilwrap_3 = byteArray.read_uint8()
	if isNilwrap_3 > 0 then
		self.wrap_3 = comboWrap()
		self.wrap_3:decode(byteArray)
	else
		self.wrap_3 = {}
	end
end

function tRepeatAll_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(52)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.tRepeatAll = tRepeatAll
M.tRepeatAll_mt = tRepeatAll_mt
end

return M
