-- genProto 自动生成, 请勿手动修改 | 内容指纹 cf4faad7
-- 协议编解码入口（唯一对外入口）。各模块实现在 pb<模块>.lua
--
-- 注意：本工程全局 require 被 LuaMemManager 重载过，对 game.* 走懒加载分支时**只登记
-- 进 class_list，不加载模块、也不返回模块本体**。这里的子模块返回值要立刻合并，所以必须
-- 显式走原始 require（对应 gLuaGen:writeEntry 的同名改动）。
local require = _G.originalRequire or _G.require

local protoMsg = {}

local modules = {
	"pbTest",
	"pbError",
	"pbCombo",
	"pbBench",
}

for _, name in ipairs(modules) do
	local m = require(name)
	for k, v in pairs(m) do
		protoMsg[k] = v
		_G[k] = v -- 兼容：老代码直接调用全局 x()
	end
end

-- msgId -> 消息类名：复用 protoName.lua（生成器产出的全量映射）
local byId = require("protoName")
protoMsg.byId = byId

-- ByteArray 构造器由同目录 ByteArray.lua 注入全局，这里只保证它被加载
require("ByteArray")

--- 按 msgId 新建空消息；msgId 未定义时返回 nil（调用方必须判空）
function protoMsg.new(msgId)
	local name = byId[msgId]
	if name == nil then return nil end
	return protoMsg[name]()
end

--- 按消息类名新建
function protoMsg.newByName(name)
	local ctor = protoMsg[name]
	if type(ctor) ~= "function" then return nil end
	return ctor()
end

--- 按 msgId 解析消息体：msgId 已被读掉，byteArray 指向 body 起点
function protoMsg.decode(msgId, byteArray)
	local obj = protoMsg.new(msgId)
	if obj == nil then return nil end
	obj:decode(byteArray)
	return obj
end

--- 组包：返回 <<msgId:16, body>>，不含长度头（长度头按帧格式由网络层补）
function protoMsg.encode(obj)
	return obj:build(ByteArray())
end

--- 整帧解析：bytes 以 2 字节 msgId 开头，返回 (实例, msgId)
function protoMsg.parse(bytes)
	local ba = ByteArray()
	ba.setBytes(bytes)
	local msgId = ba.read_uint16()
	return protoMsg.decode(msgId, ba), msgId
end

return protoMsg
