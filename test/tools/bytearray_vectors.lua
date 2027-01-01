-- ByteArray 双运行时字节对照（Lua 5.3 string.pack 版 vs Lua 5.1/LuaJIT bit+ffi 版）。
--
-- 同一份脚本、同一组值、两种实现各跑一遍，输出 "用例名<TAB>hex"，
-- 由 test/compare_bytearray_runtimes.py 逐行比对。
-- 只依赖 cwd 下的 ByteArray.lua，所以两个 target 的目录都能跑：
--   cd test/lua    && lua5.5  ../tools/bytearray_vectors.lua <out>    -- target=lua53
--   cd test/lua51  && luajit  <abs>/bytearray_vectors.lua <out>       -- target=lua51
--
-- 取值约束：两次运行必须逐字节可比，所以
--   * 64 位只用 <= 2^53 的值（LuaJIT 只有 double，更大的值本来就表示不了）；
--   * number 不塞「浮点但值为整数」的数（5.0 在 5.3 是 float、在 5.1 分不出来），
--     这类值只在各自运行时的 protoTest 里测。

local outPath = (type(OUT) == "string") and OUT or (arg and arg[1]) or "bytearray_vectors.out"

dofile("ByteArray.lua")

local ba = ByteArray()
local lines = {}
local cases = 0

local function hex(s)
   return (s:gsub(".", function(c) return string.format("%02x", string.byte(c)) end))
end

local function emit(name)
   local bytes = ba.getBytes()
   lines[#lines + 1] = name .. "\t" .. hex(bytes)
   cases = cases + 1
end

-- 写一个标量 -> 记字节 -> 同一份字节读回来必须等值
local function rt(name, value, wfn, rfn)
   ba.reset()
   ba[wfn](value)
   emit(name)
   ba.setBytes(ba.getBytes())
   local got = ba[rfn]()
   if got ~= value then
      error(string.format("%s: round-trip %s ~= %s", name, tostring(got), tostring(value)))
   end
end

-- 列表：长度前缀由生成代码写，这里只比列表本体，所以两侧都省掉长度字段
local function rtl(name, values, wfn, rfn)
   ba.reset()
   ba[wfn](values)
   emit(name)
   ba.setBytes(ba.getBytes())
   local got = ba[rfn](#values)
   if #got ~= #values then
      error(string.format("%s: 长度 %d ~= %d", name, #got, #values))
   end
   for i = 1, #values do
      if got[i] ~= values[i] then
         error(string.format("%s[%d]: %s ~= %s", name, i, tostring(got[i]), tostring(values[i])))
      end
   end
end

-- 只记字节、不做 round-trip 断言：给「读回来的类型和写进去的不一样」的用例用
-- （write_bool(0) 读回来是 false，值不相等，但两侧字节必须一致）
local function w(name, value, wfn)
   ba.reset()
   ba[wfn](value)
   emit(name)
end

-- 越界/非法入参：两个运行时必须同时抛，否则说明边界检查只有一边有
-- 没抛的一侧会把实际字节记下来（NOERR:...），方便直接看出差在哪
local function throws(name, value, wfn)
   ba.reset()
   local ok = pcall(ba[wfn], value)
   lines[#lines + 1] = name .. "\t" .. (ok and ("NOERR:" .. hex(ba.getBytes())) or "ERROR")
   cases = cases + 1
end

-- ============================================================================
-- 定宽整数：边界值 + 补码
-- ============================================================================
rt("u8_0", 0, "write_uint8", "read_uint8")
rt("u8_127", 127, "write_uint8", "read_uint8")
rt("u8_128", 128, "write_uint8", "read_uint8")
rt("u8_255", 255, "write_uint8", "read_uint8")
rt("i8_min", -128, "write_int8", "read_int8")
rt("i8_neg1", -1, "write_int8", "read_int8")
rt("i8_max", 127, "write_int8", "read_int8")

rt("u16_0", 0, "write_uint16", "read_uint16")
rt("u16_256", 256, "write_uint16", "read_uint16")
rt("u16_max", 65535, "write_uint16", "read_uint16")
rt("i16_min", -32768, "write_int16", "read_int16")
rt("i16_neg1", -1, "write_int16", "read_int16")
rt("i16_max", 32767, "write_int16", "read_int16")

rt("u32_0", 0, "write_uint32", "read_uint32")
rt("u32_65536", 65536, "write_uint32", "read_uint32")
rt("u32_max", 4294967295, "write_uint32", "read_uint32")
rt("i32_min", -2147483648, "write_int32", "read_int32")
rt("i32_neg1", -1, "write_int32", "read_int32")
rt("i32_max", 2147483647, "write_int32", "read_int32")

rt("u64_0", 0, "write_uint64", "read_uint64")
rt("u64_1", 1, "write_uint64", "read_uint64")
rt("u64_2p32m1", 4294967295, "write_uint64", "read_uint64")
rt("u64_2p32", 4294967296, "write_uint64", "read_uint64")
rt("u64_1234567890123", 1234567890123, "write_uint64", "read_uint64")
rt("u64_2p53", 9007199254740992, "write_uint64", "read_uint64")

rt("i64_neg1", -1, "write_int64", "read_int64")
rt("i64_neg2p32", -4294967296, "write_int64", "read_int64")
rt("i64_neg2p53", -9007199254740992, "write_int64", "read_int64")
rt("i64_2p40", 1099511627776, "write_int64", "read_int64")

-- 2^63 越界：两个 target 都必须抛。LuaJIT 里 9223372036854775807 这个字面量
-- 就是 2^63（实测相等），写成 <= 9223372036854775807 等于放它进来、静默写成 -2^63
throws("i64_2p63", 2^63, "write_integer")
-- 同一个 2^63 走 write_number：超 int64 上界，按浮点写（5.3 的 math.type 也判 float）
w("num_2p63", 2^63, "write_number")

-- ============================================================================
-- float / double
-- ============================================================================
rt("f32_0_5", 0.5, "write_float", "read_float")
rt("f32_neg1_5", -1.5, "write_float", "read_float")
rt("f32_3_5", 3.5, "write_float", "read_float")
rt("f32_1_25", 1.25, "write_float", "read_float")

rt("f64_0_1", 0.1, "write_double", "read_double")
rt("f64_neg1_5", -1.5, "write_double", "read_double")
rt("f64_pi", 3.141592653589793, "write_double", "read_double")
rt("f64_1e300", 1e300, "write_double", "read_double")

-- ============================================================================
-- string / binary / bool
-- ============================================================================
rt("str_empty", "", "write_string", "read_string")
rt("str_abc", "abc", "write_string", "read_string")
rt("str_utf8", "中文abc", "write_string", "read_string")
rt("bin_4", "\0\1\2\255", "write_binary", "read_binary")
-- number 当 string 传：string.pack 的 s2 会走 luaL_checklstring 自动 tostring，
-- 5.1 版原来直接 #123 报错，这里把两边钉成同一份字节
w("str_number", 123, "write_string")

rt("bool_true", true, "write_bool", "read_bool")
rt("bool_false", false, "write_bool", "read_bool")
-- 0/1 当 bool 传：Lua 里 0 是真值，`value and 1 or 0` 会把 0 写成 01（曾经的真实 bug）
w("bool_zero_int", 0, "write_bool")
w("bool_one_int", 1, "write_bool")

-- ============================================================================
-- 列表
-- ============================================================================
rtl("l_bool", { true, false, true }, "write_bool_list", "read_bool_list")
w("bool_list_int01", { 0, 1 }, "write_bool_list")
rtl("l_u8", { 0, 255, 7 }, "write_uint8_list", "read_uint8_list")
rtl("l_i8", { -128, 0, 127 }, "write_int8_list", "read_int8_list")
rtl("l_u16", { 0, 65535, 256 }, "write_uint16_list", "read_uint16_list")
rtl("l_i16", { -32768, 0, 32767 }, "write_int16_list", "read_int16_list")
rtl("l_u32", { 0, 4294967295, 65536 }, "write_uint32_list", "read_uint32_list")
rtl("l_i32", { -2147483648, 0, 2147483647 }, "write_int32_list", "read_int32_list")
rtl("l_u64", { 0, 4294967296, 1234567890123 }, "write_uint64_list", "read_uint64_list")
rtl("l_i64", { -1, -4294967296, 1099511627776 }, "write_int64_list", "read_int64_list")
rtl("l_f32", { 0.5, -1.5 }, "write_float_list", "read_float_list")
rtl("l_f64", { 0.1, 1e300 }, "write_double_list", "read_double_list")

-- ============================================================================
-- integer / number（1 字节 tag + 定宽值）
-- ============================================================================
rt("int_5", 5, "write_integer", "read_integer")
rt("int_neg5", -5, "write_integer", "read_integer")
rt("int_300", 300, "write_integer", "read_integer")
rt("int_neg300", -300, "write_integer", "read_integer")
rt("int_70000", 70000, "write_integer", "read_integer")
rt("int_5e9", 5000000000, "write_integer", "read_integer")

rt("num_300", 300, "write_number", "read_number")
rt("num_neg300", -300, "write_number", "read_number")
rt("num_2p32", 4294967296, "write_number", "read_number")
rt("num_3_5", 3.5, "write_number", "read_number")
rt("num_0_1", 0.1, "write_number", "read_number")
rt("num_1e300", 1e300, "write_number", "read_number")

-- ============================================================================
-- bytes：与 string/binary 同构，只差长度前缀位宽（lua53 用 >s4、lua51 用 wu32+ru32）。
-- 两个 target 各写了一份独立实现，所以必须单独对照；binary 是 string 的别名，
-- 已随上面的 str_* 覆盖，不必重复。
-- ============================================================================
rt("bytes_empty", "", "write_bytes", "read_bytes")
rt("bytes_abc", "abc", "write_bytes", "read_bytes")
rt("bytes_utf8", "中文abc", "write_bytes", "read_bytes")

-- 大值只做 round-trip、不 emit：hex 是明文的 2 倍，70000 B 会让对照文件多出 140KB，
-- 而它要证明的事（32 位前缀高位非零）在各 target 的 bytes_over16 里已覆盖。
-- 这里只在两个运行时各跑一遍，确认各自的大 payload 实现自洽。
do
   local big = string.rep("\0\255", 35000)   -- 70000 B
   ba.reset()
   ba.write_bytes(big)
   ba.setBytes(ba.getBytes())
   if ba.read_bytes() ~= big then
      error("bytes_70000: round-trip mismatch")
   end
end

-- ============================================================================
-- 输出
-- ============================================================================
local f = assert(io.open(outPath, "w"))
f:write(string.format("# target=%s impl=%s cases=%d\n", tostring(ba.target), tostring(ba.impl), cases))
for i = 1, #lines do
   f:write(lines[i], "\n")
end
f:close()

print(string.format("  [bytearray] target=%s impl=%s %d cases", tostring(ba.target), tostring(ba.impl), cases))
