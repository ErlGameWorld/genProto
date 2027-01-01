#!/usr/bin/env lua5.5
-- Lua 侧的全量 round-trip 断言，用例集与 test/erl/protoTest.erl 一一对应。
-- 运行（在 test/lua 下）：lua protoTest.lua
--
-- 和 codec_test 的分工：
--   codec_test  只跑跨语言共用的 5 条向量（要跟其它语言对字节、对 json）
--   protoTest   跑本语言能表达的边界值：各宽度 min/max、空容器、allType 的 56 个
--               字段全量矩阵、嵌套/同类型多列表
--
-- 与 Erlang 版只有语言能力上的差异，写用例时必须遵守：
--   1. Lua 整数是有符号 64 位，uint64 的上半段（> maxinteger）表示不了，
--      uv64 / luint64 最大只到 math.maxinteger。
--   2. 数字分 integer / float 两个子类型（math.type）。number 字段给整数值就走
--      integer 布局，给 1.5 这种就走 float32/double 布局，跟 Erlang 一致。
--   3. record 字段的默认值是 {}，列表默认也是 {}，空表在编码时写 tag 0 / 长度 0。
--   4. 浮点比较用 == 即可（round-trip 是位精确的，float32 分支只放能精确还原的值）。

dofile("ByteArray.lua")
dofile("protoMsg.lua")

local count = 0

-- ============================================================================
-- 编解码与断言
-- ============================================================================

local function encode_msg(m)
   local ba = ByteArray()
   m:encode(ba)
   return ba.getBytes()
end

local function decode_msg(factory, bytes)
   local ba = ByteArray()
   ba.setBytes(bytes)
   local m = factory()
   m:decode(ba)
   return m
end

local function eq(a, b, path)
   local ta, tb = type(a), type(b)
   if ta ~= tb then
      error(string.format("%s: %s ~= %s", path, ta, tb))
   end
   if ta ~= "table" then
      if a ~= b then
         error(string.format("%s: %s ~= %s", path, tostring(a), tostring(b)))
      end
      return
   end
   for k, v in pairs(a) do
      eq(v, b[k], path .. "." .. tostring(k))
   end
   for k in pairs(b) do
      if a[k] == nil then
         error(string.format("%s: extra key %s", path, tostring(k)))
      end
   end
end

local function run(name, factory, term)
   local bytes = encode_msg(term)
   local back = decode_msg(factory, bytes)
   eq(term, back, name)
   count = count + 1
   print(string.format("  [lua round-trip] %-24s %4d B ok", name, #bytes))
end

-- ============================================================================
-- 用例集合
-- ============================================================================

-- 标量：每种宽度都取 min/max，验证符号位和位宽没写反
local function scalar_cases()
   local m

   m = tbool(); m.flag = true
   run("tbool_true", tbool, m)
   m = tbool(); m.flag = false
   run("tbool_false", tbool, m)

   m = tint8(); m.int1, m.int2 = -128, 127
   run("tint8_minmax", tint8, m)
   m = tuint8(); m.int1, m.int2 = 0, 255
   run("tuint8_minmax", tuint8, m)
   m = tint16(); m.int1, m.int2 = -32768, 32767
   run("tint16_minmax", tint16, m)
   m = tuint16(); m.int1, m.int2 = 0, 65535
   run("tuint16_minmax", tuint16, m)

   -- 10 个同类型字段，值全不同：能抓出「临时变量复用导致串字段」
   m = tint32()
   m.int1, m.int2, m.int3, m.int4, m.int5 = -2147483648, 2147483647, -1, 0, 1
   m.int6, m.int7, m.int8, m.int9, m.int10 = -128, 127, 65536, -65536, 678665
   run("tint32_10fields", tint32, m)

   m = tuint32(); m.int1, m.int2 = 0, 4294967295
   run("tuint32_minmax", tuint32, m)
   m = tint64(); m.int1, m.int2 = math.mininteger, math.maxinteger
   run("tint64_minmax", tint64, m)
   m = tuint64(); m.int1, m.int2 = 0, math.maxinteger
   run("tuint64_minmax", tuint64, m)

   -- 变长整数（tag + 定宽），和大端定宽是两套编码：8/16/32/64 四个位宽走一遍
   m = tinteger()
   m.int1, m.int2, m.int3, m.int4 = math.mininteger, math.maxinteger, -1, 0
   m.int5, m.int6, m.int7, m.int8 = 1, -128, 127, 65536
   run("tinteger_zigzag", tinteger, m)

   -- number：整数/浮点自适应。float1 走 32 位分支，float2 超 float32 上界走 64 位
   m = tnumber()
   m.int1, m.int2, m.int3, m.int4 = math.mininteger, math.maxinteger, -1, 0
   m.int5, m.int6, m.int7, m.int8 = 1, 2147483647, -2147483648, 128
   m.float1, m.float2 = 1.5, 1.0e300
   run("tnumber_both_branch", tnumber, m)

   m = tfloat(); m.int1, m.int2 = 1.5, -2.25
   run("tfloat_exact", tfloat, m)
   m = tdouble(); m.int1, m.int2 = 3.141592653589793, -1.0e300
   run("tdouble", tdouble, m)
   m = tstring(); m.int1, m.int2 = "", "这是一个测试"
   run("tstring_empty_cjk", tstring, m)
end

-- 列表：空列表 + 边界元素，验证 16 位长度前缀和元素编码
local function list_cases()
   local m

   m = tlistbool(); m.int1 = { true, false, true, false }
   run("tlistbool", tlistbool, m)
   m = tlistint8(); m.int1 = { -128, -1, 0, 127 }
   run("tlistint8", tlistint8, m)
   m = tlistuint8(); m.int1 = { 0, 1, 127, 255 }
   run("tlistuint8", tlistuint8, m)
   m = tlistint16(); m.int1 = { -32768, 0, 32767 }
   run("tlistint16", tlistint16, m)
   m = tlistuint16(); m.int1 = { 0, 65535 }
   run("tlistuint16", tlistuint16, m)

   m = tlistint32(); m.int1 = {}
   run("tlistint32_empty", tlistint32, m)
   m = tlistint32(); m.int1 = { -2147483648, -1, 0, 1, 2147483647 }
   run("tlistint32_full", tlistint32, m)

   m = tlistuint32(); m.int1 = { 0, 4294967295 }
   run("tlistuint32", tlistuint32, m)
   m = tlistint64(); m.int1 = { math.mininteger, math.maxinteger }
   run("tlistint64", tlistint64, m)
   m = tlistuint64(); m.int1 = { 0, math.maxinteger }
   run("tlistuint64", tlistuint64, m)
   m = tlistinteger(); m.int1 = { math.mininteger, -1, 0, math.maxinteger }
   run("tlistinteger", tlistinteger, m)
   m = tlistnumber(); m.int1 = { -128, 0, 127, 1.5, 1.0e300 }
   run("tlistnumber", tlistnumber, m)
   m = tlistfloat(); m.int1 = { 1.5, -2.25, 65536.0, 0.5 }
   run("tlistfloat", tlistfloat, m)
   m = tlistdouble(); m.int1 = { 3.141592653589793, -1.0e300 }
   run("tlistdouble", tlistdouble, m)
   m = tliststring(); m.int1 = { "", "abc", "汉字" }
   run("tliststring", tliststring, m)

   m = tlistunion()
   local u1, u2 = union(), union()
   u1.test, u1.type = "", 0
   u2.test, u2.type = "x", 1
   m.int1 = { u1, u2 }
   run("tlistunion", tlistunion, m)
end

-- 结构：空 record / 嵌套 / 同类型双列表 / binary / map / oneof
local function leaf(aa, type_)
   local pn = phoneNumber()
   pn.number = test()
   pn.number.aa = aa
   pn.type = type_
   return pn
end

local function struct_cases()
   local m

   m = test(); m.aa = "hello"
   run("test_one_field", test, m)

   run("phoneNumber", phoneNumber, leaf("123456789", 2))

   m = person()
   m.name, m.id, m.email = "Alice", 10000, "a@b.c"
   m.phone = { leaf("111", 1), leaf("222", 2) }
   run("person_nested", person, m)

   -- 两个 list[person]：内容故意不同，验证同类型多列表不串值
   m = addressBook()
   local p1 = person()
   p1.name, p1.id, p1.email = "Alice", 1, ""
   p1.phone = { leaf("1", 1) }
   local p2 = person()
   p2.name, p2.id, p2.email = "Bob", 2, "b@b"
   p2.phone = {}
   local p3 = person()
   p3.name, p3.id, p3.email = "Cid", 3, ""
   p3.phone = {}
   m.person = { p1 }
   m.other = { p2, p3 }
   run("addressBook_two_lists", addressBook, m)

   run("testnull_empty", testnull, testnull())

   m = tbinary(); m.data, m.chunks = "", {}
   run("tbinary_empty", tbinary, m)
   m = tbinary(); m.data = string.char(0, 1, 2, 255)
   m.chunks = { "", "x", string.char(1, 2, 3) }
   run("tbinary_full", tbinary, m)

   m = tmap(); m.attrs, m.names, m.phones = {}, {}, {}
   run("tmap_empty", tmap, m)
   m = tmap()
   m.attrs = { a = 1, b = -1 }
   m.names = { [1] = "x", [-1] = "y" }
   m.phones = { p = leaf("n", 7) }
   run("tmap_full", tmap, m)

   m = toneof(); m.reason, m.item, m.item2, m.tip = 0, nil, nil, ""
   run("toneof_all_nil", toneof, m)
   m = toneof(); m.reason, m.item, m.item2, m.tip = 1, { 1, 100 }, nil, "hi"
   run("toneof_scalar", toneof, m)
   m = toneof(); m.reason, m.item, m.item2, m.tip = 2, nil, { 2, "c1" }, ""
   run("toneof_string", toneof, m)
   m = toneof(); m.reason, m.item, m.item2, m.tip = 3, { 3, leaf("138", 2) }, nil, "ok"
   run("toneof_record", toneof, m)
end

-- allType：56 个字段一次覆盖全部标量与列表。
-- 三个方向：全默认 / 全最小 / 全最大；另外单独一条只改浮点。
local function all_type_zero()
   return allType()
end

local function all_type_min()
   local m = allType()
   m.flag = false
   m.v8, m.uv8, m.v16, m.uv16 = -128, 0, -32768, 0
   m.v32, m.uv32 = -2147483648, 0
   m.v64, m.uv64 = math.mininteger, 0
   m.inte8, m.uinte8, m.inte16, m.uinte16 = -128, 0, -32768, 0
   m.inte32, m.uinte32 = -2147483648, 0
   m.inte64, m.uinte64 = -9007199254740991, 0
   m.num8, m.unum8, m.num16, m.unum16 = -128, 0, -32768, 0
   m.num32, m.unum32 = -2147483648, 0
   m.num64, m.unum64 = -9007199254740991, 0
   m.numfloat, m.numdouble = 0, 0
   m.f32, m.f64 = -1.5, -1.0e300
   m.string1, m.string2 = "", ""
   do
      local u = union(); u.test, u.type = "", -2147483648
      m.uval = u
   end
   m.lbool = { false }
   m.lint8, m.luint8 = { -128 }, { 0 }
   m.lint16, m.luint16 = { -32768 }, { 0 }
   m.lint32, m.luint32 = { -2147483648 }, { 0 }
   m.lint64, m.luint64 = { math.mininteger }, { 0 }
   m.linte8, m.linte16 = { -128 }, { -32768 }
   m.linte32, m.linte64 = { -2147483648 }, { -9007199254740991 }
   m.lnum8, m.lnum16 = { -128 }, { -32768 }
   m.lnum32, m.lnum64 = { -2147483648 }, { -9007199254740991 }
   m.lnfloat32, m.lnfloat64 = { -1.5 }, { -1.0e300 }
   m.lfloat, m.ldouble = { -1.5 }, { -1.0e300 }
   m.lstring = { "" }
   do
      local u = union(); u.test, u.type = "", 0
      m.lunion = { u }
   end
   return m
end

local function all_type_max()
   local m = allType()
   m.flag = true
   m.v8, m.uv8, m.v16, m.uv16 = 127, 255, 32767, 65535
   m.v32, m.uv32 = 2147483647, 4294967295
   m.v64, m.uv64 = math.maxinteger, math.maxinteger
   m.inte8, m.uinte8, m.inte16, m.uinte16 = 127, 255, 32767, 65535
   m.inte32, m.uinte32 = 2147483647, 4294967295
   m.inte64, m.uinte64 = 9007199254740991, 9007199254740991
   m.num8, m.unum8, m.num16, m.unum16 = 127, 255, 32767, 65535
   m.num32, m.unum32 = 2147483647, 4294967295
   m.num64, m.unum64 = 9007199254740991, 9007199254740991
   m.numfloat, m.numdouble = 1.5, 1.0e300
   m.f32, m.f64 = 1.5, 1.0e300
   m.string1, m.string2 = "this is a test!!!!", "这是一个测试"
   do
      local u = union(); u.test, u.type = "u", 2147483647
      m.uval = u
   end
   m.lbool = { true, false }
   m.lint8, m.luint8 = { 127 }, { 255 }
   m.lint16, m.luint16 = { 32767 }, { 65535 }
   m.lint32, m.luint32 = { 2147483647 }, { 4294967295 }
   m.lint64, m.luint64 = { math.maxinteger }, { math.maxinteger }
   m.linte8, m.linte16 = { 127 }, { 32767 }
   m.linte32, m.linte64 = { 2147483647 }, { 9007199254740991 }
   m.lnum8, m.lnum16 = { 127 }, { 32767 }
   m.lnum32, m.lnum64 = { 2147483647 }, { 9007199254740991 }
   m.lnfloat32, m.lnfloat64 = { 1.5 }, { 1.0e300 }
   m.lfloat, m.ldouble = { 1.5 }, { 1.0e300 }
   m.lstring = { "abc", "汉字" }
   do
      local u1, u2 = union(), union()
      u1.test, u1.type = "a", 1
      u2.test, u2.type = "", 0
      m.lunion = { u1, u2 }
   end
   return m
end

local function all_type_floats()
   local m = allType()
   m.f32, m.f64 = 1.5, -1.0e300
   m.numfloat, m.numdouble = 0.1, 1.0e300
   m.lfloat, m.ldouble = { 1.5 }, { -1.0e300 }
   m.lnfloat32, m.lnfloat64 = { 1.5 }, { -1.0e300 }
   return m
end

local function all_type_cases()
   run("allType_zero", allType, all_type_zero())
   run("allType_min", allType, all_type_min())
   run("allType_max", allType, all_type_max())
   run("allType_floats", allType, all_type_floats())
end

-- ============================================================================
-- 导出 allType 的实际字节，供 compare_proto_vectors 四语言比对
-- ============================================================================

local function bytes_to_hex(s)
   return (s:gsub('.', function(c)
      return string.format('%02x', string.byte(c))
   end))
end

local function export_proto_vectors()
   local cases = {
      { "allType_zero", all_type_zero() },
      { "allType_min", all_type_min() },
      { "allType_max", all_type_max() },
      { "allType_floats", all_type_floats() },
   }
   local path = "../vectors/proto_lua.json"
   local f = assert(io.open(path, "w"))
   f:write('{\n  "lang": "lua",\n  "cases": [\n')
   for i, c in ipairs(cases) do
      f:write(string.format('    {"name": "%s", "body_hex": "%s"}%s\n',
         c[1], bytes_to_hex(encode_msg(c[2])), i < #cases and "," or ""))
   end
   f:write("  ]\n}\n")
   f:close()
   print(string.format("  [export] %s (%d cases)", path, #cases))
end

-- ============================================================================
-- 跨语言解码：解其它语言编出的字节，dump 出来给 compare_xdecode 对照
-- ============================================================================
--
-- compare_proto_vectors 只证明「同一份数据四语言编出的字节一样」，推不出
-- 「A 写的 B 能读懂」。这里每种语言都去解另外三语言的字节，把解出来的数据 dump
-- 成 JSON，再由 compare_xdecode.ts 逐字段对照。
--
-- dump 里刻意不出现裸 JSON number：整数写成 "i:123"（JS 的 number 只有 2^53，
-- uint64 会失真），浮点写成 "d:<double 位模式 hex>"（避开浮点格式化差异）。

local function double_hex(v)
   return (string.pack(">d", v):gsub(".", function(c)
      return string.format("%02x", string.byte(c))
   end))
end

local function hex_to_bytes(hex)
   return (hex:gsub("%x%x", function(cc)
      return string.char(tonumber(cc, 16))
   end))
end

-- allType 里唯一的子 record 字段。Lua 的 table 分不出「空 record」和「空 list」，
-- 只能按字段名认；这份白名单跟着 proto/0_test.mpdf 的 allType 走。
local RECORD_FIELDS = { uval = true }

local dump_value

local function dump_record(v)
   local keys = {}
   for k in pairs(v) do
      if type(k) == "string" and k ~= "msgId" then
         keys[#keys + 1] = k
      end
   end
   table.sort(keys)
   local fields = {}
   for _, k in ipairs(keys) do
      fields[#fields + 1] = { k, dump_value(v[k], RECORD_FIELDS[k] == true) }
   end
   return { k = "obj", v = fields }
end

dump_value = function(v, as_record)
   local t = type(v)
   if t == "nil" then return { k = "raw", v = "null" } end
   if t == "boolean" then return { k = "raw", v = tostring(v) } end
   if t == "string" then return { k = "str", v = "s:" .. v } end
   if t == "number" then
      -- 整数按整数写，浮点按「数学值」判：整数值且能放进 2^53 也写成整数形式，
      -- 跟 Erl/TS/C# 的判定一致
      if math.type(v) == "integer"
         or (v == math.floor(v) and math.abs(v) <= 9007199254740991) then
         return { k = "str", v = "i:" .. string.format("%d", v) }
      end
      return { k = "str", v = "d:" .. double_hex(v) }
   end
   if t == "table" then
      -- 带 msgId 的一定是 record（列表不会有这个键）；空表则看字段声明
      if as_record or rawget(v, "msgId") ~= nil then
         -- 未设置的子 record 是 {}（没有 msgId），其它语言那边是 null
         if rawget(v, "msgId") == nil and next(v) == nil then
            return { k = "raw", v = "null" }
         end
         return dump_record(v)
      end
      local arr = {}
      for i = 1, #v do arr[i] = dump_value(v[i], false) end
      return { k = "arr", v = arr }
   end
   error("dump_value: unsupported " .. t)
end

local function json_escape(s)
   return (s:gsub('[%c"\\]', function(c)
      if c == '"' then return '\\"' end
      if c == "\\" then return "\\\\" end
      if c == "\n" then return "\\n" end
      if c == "\r" then return "\\r" end
      if c == "\t" then return "\\t" end
      return string.format("\\u%04x", string.byte(c))
   end))
end

local function json_encode(n)
   if n.k == "raw" then return n.v end
   if n.k == "str" then return '"' .. json_escape(n.v) .. '"' end
   local parts = {}
   if n.k == "arr" then
      for i, x in ipairs(n.v) do parts[i] = json_encode(x) end
      return "[" .. table.concat(parts, ",") .. "]"
   end
   -- obj：键值对保持 dump 时的有序排列
   for i, kv in ipairs(n.v) do
      parts[i] = '"' .. json_escape(kv[1]) .. '":' .. json_encode(kv[2])
   end
   return "{" .. table.concat(parts, ",") .. "}"
end

local function read_proto_vectors(path)
   local f = io.open(path, "r")
   if not f then return nil end
   local text = f:read("a")
   f:close()
   local map = {}
   for name, hex in text:gmatch('"name"%s*:%s*"([%w_]+)"%s*,%s*"body_hex"%s*:%s*"(%x*)"') do
      map[name] = hex
   end
   return map
end

local function cross_decode()
   local sources = {}
   for _, lang in ipairs({ "erl", "ts", "cs", "lua" }) do
      local map = read_proto_vectors("../vectors/proto_" .. lang .. ".json")
      if map then sources[#sources + 1] = { lang = lang, map = map } end
   end

   local cases = {}
   for _, name in ipairs({ "allType_zero", "allType_min", "allType_max", "allType_floats" }) do
      local decoded = {}
      for _, src in ipairs(sources) do
         local hex = src.map[name]
         if hex then
            local bytes = hex_to_bytes(hex)
            local msg = decode_msg(allType, bytes)
            -- 解完再编回去必须一字不差：能拦住「漏读某字段、编码时也刚好不写它」
            local again = encode_msg(msg)
            if again ~= bytes then
               error(string.format(
                  "%s: re-encode after decoding %s bytes differs (%d vs %d bytes)",
                  name, src.lang, #again, #bytes))
            end
            decoded[#decoded + 1] = { src.lang, dump_value(msg, true) }
         end
      end
      cases[#cases + 1] = { name, { k = "obj", v = decoded } }
   end

   local path = "../vectors/xdecode_lua.json"
   local f = assert(io.open(path, "w"))
   f:write('{\n  "lang": "lua",\n  "cases": [\n')
   for i, c in ipairs(cases) do
      f:write(string.format('    {"name": "%s", "decoded": %s}%s\n',
         c[1], json_encode(c[2]), i < #cases and "," or ""))
   end
   f:write("  ]\n}\n")
   f:close()
   print(string.format("  [xdecode] lua <- %d source(s), %d cases", #sources, #cases))
end

if arg and arg[1] == "cross" then
   cross_decode()
else
   print("protoTest.lua")
   scalar_cases()
   list_cases()
   struct_cases()
   all_type_cases()
   export_proto_vectors()
   print(string.format("protoTest.lua: %d cases all ok", count))
end
