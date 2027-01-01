-- genProto 自动生成, 请勿手动修改 | 内容指纹 3304a9ce
-- 运行时基线: Lua 5.1 / LuaJIT 2.1 (bit + ffi) | target=lua51
-- ByteArray（Lua 5.1 / LuaJIT 2.1 版）
--
-- 与 gLuaCode.lua（Lua 5.3+ string.pack 版）**逐字节等价**，方法名与语义完全一致，
-- 所以 pb*.lua 在两个 target 下是同一份文件，只有本文件不同。
--
-- 依赖：bit（LuaJIT 内置）做整数拆字节；float/double 走 ffi（LuaJIT 内置）。
-- 没有 bit 直接报错——纯 Lua 5.3+ 请用 `genProto ... lua <dir>` 生成 string.pack 版。
--
-- 和 5.3 版的已知行为差异（都是 LuaJIT 能力所限，不是 bug）：
--   * 越界值不报错：string.pack(">I1", 300) 会抛，band 则静默取模（300 -> 44）。
--     要严格报错，检查要加在 ba.write_uint8 / ba.write_int8 这些**对外的入口**上，
--     不能加在下面的 wu8/wu16/wu32 里——它们被有符号写入共用，
--     wu8 收到 -1 是正常的（补码），加范围检查会误伤 write_int8(-1)。
--   * uint64/int64 用 double 承载，> 2^53 的值只有 {hi, lo} 表能全精度写
--     （read_uint64_hi_lo 读得回来）。
--   * 没有 math.type：number 的整数值按 integer tag 写（跟 Erlang 的 is_integer
--     分支一致）；但「浮点且值为整数」的 5.0 在 5.3 版会写 33/65、这里写整数 tag，
--     所以 number 字段不要塞浮点整数值。

local ok_bit, bit = pcall(require, "bit")
if not ok_bit then
	error(
		"ByteArray(lua51): 当前运行时没有 bit 库（本文件是 LuaJIT / Lua 5.1 版）；"
		.. "Lua 5.3+ 请用 `genProto ... lua <dir>` 生成 string.pack 版", 0)
end

local band, rshift = bit.band, bit.rshift
local floor = math.floor

local ok_ffi, ffi = pcall(require, "ffi")
local f32buf, f32u, f64buf, f64u, LE
if ok_ffi then
	f32buf = ffi.new("float[1]")
	f32u = ffi.cast("uint32_t*", f32buf)
	f64buf = ffi.new("double[1]")
	f64u = ffi.cast("uint32_t*", f64buf)
	LE = ffi.abi("le")
end

function ByteArray()
	local chunks, nchunks = {}, 0
	local rbuf, mPos = "", 1
	local ba = {}

	ba.target = "lua51"
	ba.impl = ok_ffi and "luajit" or "pack"

	local function push(s)
		nchunks = nchunks + 1
		chunks[nchunks] = s
	end

	-- 裸写：负数按补码取低 8 位。band/rshift 把入参当 uint32 看，
	-- 所以 -1 写出来是 FF FF FF FF，与 Erlang 的 <<-1:32>> 一致。
	local function wu8(v)
		push(string.char(band(v, 0xff)))
	end

	local function wu16(v)
		push(string.char(band(rshift(v, 8), 0xff), band(v, 0xff)))
	end

	local function wu32(v)
		push(string.char(
			band(rshift(v, 24), 0xff),
			band(rshift(v, 16), 0xff),
			band(rshift(v, 8), 0xff),
			band(v, 0xff)))
	end

	local function ru8()
		local b = string.byte(rbuf, mPos)
		if not b then error("ByteArray: 数据不够 (read_uint8)", 3) end
		mPos = mPos + 1
		return b
	end

	local function ru16()
		local a, b = string.byte(rbuf, mPos, mPos + 1)
		if not b then error("ByteArray: 数据不够 (read_uint16)", 3) end
		mPos = mPos + 2
		return a * 256 + b
	end

	local function ru32()
		local a, b, c, d = string.byte(rbuf, mPos, mPos + 3)
		if not d then error("ByteArray: 数据不够 (read_uint32)", 3) end
		mPos = mPos + 4
		return ((a * 256 + b) * 256 + c) * 256 + d
	end

	ba.reset = function()
		chunks = {}
		nchunks = 0
		rbuf = ""
		mPos = 1
	end

	ba.setBytes = function(buf)
		if type(buf) == "string" then
			rbuf = buf
			mPos = 1
		else
			ba.reset()
		end
	end

	ba.getBytes = function()
		if nchunks == 0 then
			return rbuf
		end
		if nchunks == 1 then
			return chunks[1]
		end
		return table.concat(chunks)
	end

	ba.toString = function(buff, radix, separator)
		radix = radix or 16
		if radix == 8 then
			radix = "%03o"
		elseif radix == 16 then
			radix = "%02X"
		else
			radix = "%03u"
		end
		separator = separator or " "
		local bytes = {}
		for i = 1, #buff do
			bytes[i] = string.format(radix .. separator, string.byte(buff, i))
		end
		return table.concat(bytes)
	end

	-- ==========================================================================
	-- 定宽整数：有符号/无符号共用同一段写入（字节层都是补码），
	-- 区别只在解码时要不要减去 2^n
	-- ==========================================================================
	ba.write_uint8 = wu8
	ba.write_int8 = wu8
	ba.write_uint16 = wu16
	ba.write_int16 = wu16
	ba.write_uint32 = wu32
	ba.write_int32 = wu32

	ba.read_uint8 = ru8
	ba.read_uint16 = ru16
	ba.read_uint32 = ru32

	ba.read_int8 = function()
		local v = ru8()
		if v >= 128 then v = v - 256 end
		return v
	end

	ba.read_int16 = function()
		local v = ru16()
		if v >= 32768 then v = v - 65536 end
		return v
	end

	ba.read_int32 = function()
		local v = ru32()
		if v >= 2147483648 then v = v - 4294967296 end
		return v
	end

	-- 64 位：hi/lo 两个 32 位。number 入参 <= 2^53 精确，超过就传 {hi, lo}。
	ba.write_uint64 = function(v)
		if type(v) == "table" then
			wu32(v[1])
			wu32(v[2])
			return
		end
		local hi = floor(v / 4294967296)
		wu32(hi)
		wu32(v - hi * 4294967296)
	end

	-- 负数走同一条路：floor(-1/2^32) = -1，低 32 位是 2^32-1，正好是补码
	ba.write_int64 = ba.write_uint64

	ba.read_uint64 = function()
		local hi = ru32()
		return hi * 4294967296 + ru32()
	end

	ba.read_int64 = function()
		local hi = ru32()
		local lo = ru32()
		if hi >= 2147483648 then hi = hi - 4294967296 end
		return hi * 4294967296 + lo
	end

	-- 全 64 位精确的那一套，需要时显式用
	ba.read_uint64_hi_lo = function()
		local hi = ru32()
		local lo = ru32()
		return hi, lo
	end

	-- ==========================================================================
	-- float / double：ffi 直接看 IEEE 位模式
	-- ==========================================================================
	if ok_ffi then
		local function float32_exact(v)
			f32buf[0] = v
			return f32buf[0] == v
		end
		ba.float32_exact = float32_exact

		ba.write_float = function(v)
			f32buf[0] = v
			-- 不要 bswap：小端机器上 float 的 4 个字节在内存里本来就是「反着」放的，
			-- 按 uint32 读出来正好还原成 IEEE 位模式，再按大端写出去就是对的
			wu32(f32u[0])
		end

		ba.read_float = function()
			f32u[0] = ru32()
			return f32buf[0]
		end

		ba.write_double = function(v)
			f64buf[0] = v
			if LE then
				wu32(f64u[1])
				wu32(f64u[0])
			else
				wu32(f64u[0])
				wu32(f64u[1])
			end
		end

		ba.read_double = function()
			local hi = ru32()
			local lo = ru32()
			if LE then
				f64u[0] = lo
				f64u[1] = hi
			else
				f64u[0] = hi
				f64u[1] = lo
			end
			return f64buf[0]
		end
	else
		-- 没有 ffi 的运行时：只有 string.pack 能救，否则这里直接报
		assert(type(string.pack) == "function",
			"ByteArray(lua51): 既没有 ffi 也没有 string.pack，无法处理 float/double")

		ba.float32_exact = function(v)
			return (string.unpack(">f", string.pack(">f", v))) == v
		end

		ba.write_float = function(v)
			push(string.pack(">f", v))
		end

		ba.read_float = function()
			local v
			v, mPos = string.unpack(">f", rbuf, mPos)
			return v
		end

		ba.write_double = function(v)
			push(string.pack(">d", v))
		end

		ba.read_double = function()
			local v
			v, mPos = string.unpack(">d", rbuf, mPos)
			return v
		end
	end

	-- ==========================================================================
	-- string / binary：2 字节长度 + 原文（#s 是字节长度，中文不会算错）
	-- ==========================================================================
	ba.write_string = function(s)
		-- string.pack 的 s2 走 luaL_checklstring，number 会被转成字符串；
		-- 这里补上同样的转换，否则 #123 直接报 "attempt to get length"
		if type(s) == "number" then s = tostring(s) end
		local n = #s
		if n > 65535 then
			error("write_string: string too long: " .. n, 2)
		end
		wu16(n)
		push(s)
	end

	ba.read_string = function()
		local n = ru16()
		if n == 0 then return "" end
		local s = string.sub(rbuf, mPos, mPos + n - 1)
		if #s ~= n then error("ByteArray: 数据不够 (read_string)", 3) end
		mPos = mPos + n
		return s
	end

	ba.read_binary = ba.read_string
	ba.write_binary = ba.write_string

	-- ==========================================================================
	-- bytes：线格式与 binary 完全一样，只是长度前缀 4 字节（上限 2^32-1）
	-- ==========================================================================
	ba.write_bytes = function(s)
		if type(s) == "number" then s = tostring(s) end
		local n = #s
		if n > 4294967295 then
			error("write_bytes: bytes too long: " .. n, 2)
		end
		wu32(n)
		push(s)
	end

	ba.read_bytes = function()
		local n = ru32()
		if n == 0 then return "" end
		local s = string.sub(rbuf, mPos, mPos + n - 1)
		if #s ~= n then error("ByteArray: 数据不够 (read_bytes)", 3) end
		mPos = mPos + n
		return s
	end

	-- ==========================================================================
	-- bool
	-- ==========================================================================
	ba.read_bool = function()
		return ru8() == 1
	end

	-- 只有 true / 1 才写 1：Lua 里 0 是真值，旧写法 value and 1 or 0 会把 0 写成 1
	ba.write_bool = function(value)
		wu8((value == true or value == 1) and 1 or 0)
	end

	-- ==========================================================================
	-- 定宽列表
	-- ==========================================================================
	local function writeList(fn, arr)
		for i = 1, #arr do fn(arr[i]) end
	end

	local function readList(fn, count)
		local out = {}
		for i = 1, count do out[i] = fn() end
		return out
	end

	ba.write_bool_list = function(arr)
		for i = 1, #arr do
			wu8((arr[i] == true or arr[i] == 1) and 1 or 0)
		end
	end

	ba.read_bool_list = function(count)
		local out = {}
		for i = 1, count do out[i] = ru8() == 1 end
		return out
	end

	ba.write_int8_list = function(arr) writeList(wu8, arr) end
	ba.read_int8_list = function(count) return readList(ba.read_int8, count) end
	ba.write_uint8_list = function(arr) writeList(wu8, arr) end
	ba.read_uint8_list = function(count) return readList(ru8, count) end
	ba.write_int16_list = function(arr) writeList(wu16, arr) end
	ba.read_int16_list = function(count) return readList(ba.read_int16, count) end
	ba.write_uint16_list = function(arr) writeList(wu16, arr) end
	ba.read_uint16_list = function(count) return readList(ru16, count) end
	ba.write_int32_list = function(arr) writeList(wu32, arr) end
	ba.read_int32_list = function(count) return readList(ba.read_int32, count) end
	ba.write_uint32_list = function(arr) writeList(wu32, arr) end
	ba.read_uint32_list = function(count) return readList(ru32, count) end
	ba.write_int64_list = function(arr) writeList(ba.write_int64, arr) end
	ba.read_int64_list = function(count) return readList(ba.read_int64, count) end
	ba.write_uint64_list = function(arr) writeList(ba.write_uint64, arr) end
	ba.read_uint64_list = function(count) return readList(ba.read_uint64, count) end
	ba.write_float_list = function(arr) writeList(ba.write_float, arr) end
	ba.read_float_list = function(count) return readList(ba.read_float, count) end
	ba.write_double_list = function(arr) writeList(ba.write_double, arr) end
	ba.read_double_list = function(count) return readList(ba.read_double, count) end

	-- ==========================================================================
	-- integer / number：1 字节 tag + 定宽值
	-- ==========================================================================
	ba.read_integer = function()
		local tag = ru8()
		if tag == 8 then
			return ba.read_int8()
		elseif tag == 16 then
			return ba.read_int16()
		elseif tag == 32 then
			return ba.read_int32()
		elseif tag == 64 then
			return ba.read_int64()
		else
			error("Unknown integer tag: " .. tostring(tag))
		end
	end

	ba.write_integer = function(value)
		if value >= -128 and value <= 127 then
			wu8(8)
			wu8(value)
		elseif value >= -32768 and value <= 32767 then
			wu8(16)
			wu16(value)
		elseif value >= -2147483648 and value <= 2147483647 then
			wu8(32)
			wu32(value)
		elseif value >= -9223372036854775808 and value < 9223372036854775808 then
			-- 上界必须写 2^63 并用 <：LuaJIT 里 9223372036854775807 是 double，
			-- 实际等于 2^63（实测 9223372036854775807 == 2^63 为 true），
			-- 写成 <= 9223372036854775807 等于放 2^63 进来，静默写成 -2^63
			wu8(64)
			ba.write_uint64(value)
		else
			error("Integer out of range: " .. tostring(value))
		end
	end

	ba.read_number = function()
		local tag = ru8()
		if tag == 8 then
			return ba.read_int8()
		elseif tag == 16 then
			return ba.read_int16()
		elseif tag == 32 then
			return ba.read_int32()
		elseif tag == 64 then
			return ba.read_int64()
		elseif tag == 33 then
			return ba.read_float()
		elseif tag == 65 then
			return ba.read_double()
		else
			error("Invalid number tag: " .. tostring(tag))
		end
	end

	ba.write_number = function(value)
		if type(value) ~= "number" then
			error("Not a number: " .. tostring(value))
		end
		-- LuaJIT 没有 math.type：整数值按 integer 走，与 Erlang is_integer 分支一致。
		-- 上界同 write_integer，用 2^63 加 <，否则 2^63 会被当成整数写进去
		if value == floor(value) and value >= -9223372036854775808 and value < 9223372036854775808 then
			ba.write_integer(value)
			return
		end
		-- float32 只在能精确还原时才用，否则写 double（与其它语言一致）
		if value >= -3.402823466e+38 and value <= 3.402823466e+38 and ba.float32_exact(value) then
			wu8(33)
			if ok_ffi then
				wu32(f32u[0])
			else
				push(string.pack(">f", value))
			end
			return
		end
		wu8(65)
		if ok_ffi then
			f64buf[0] = value
			if LE then
				wu32(f64u[1])
				wu32(f64u[0])
			else
				wu32(f64u[0])
				wu32(f64u[1])
			end
		else
			push(string.pack(">d", value))
		end
	end

	return ba
end
