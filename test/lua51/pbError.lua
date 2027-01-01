-- genProto 自动生成, 请勿手动修改 | 内容指纹 2b35c64e
-- 模块 1_error -> pbError：本文件由 genProto 按 mpdf 模块拆分生成
local M = {}

do
local person1_mt = {}
person1_mt.__index = person1_mt

-- person info
-- 注释 tttttt33 辅导费
-- 1111 tttttt33 辅导费
local function person1()
	return setmetatable({
		msgId = 40,
		name = "",   -- 名字
		id = 0,      -- 错误码 其他注释辅导费
		email = "",  -- tttttt33 辅导费
		phone = {},  -- list of phoneNumber，来自 0_test
	}, person1_mt)
end

function person1_mt:encode(byteArray)
	byteArray.write_string(self.name)
	byteArray.write_int32(self.id)
	byteArray.write_string(self.email)
	byteArray.write_uint16(#(self.phone))
	for _, v in ipairs(self.phone) do
		byteArray = v:encode(byteArray)
	end
	return byteArray
end

function person1_mt:decode(byteArray)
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

function person1_mt:build(byteArray)
	byteArray.reset()
	byteArray.write_uint16(40)
	self:encode(byteArray)
	return byteArray.getBytes()
end

M.person1 = person1
M.person1_mt = person1_mt
end

return M
