#!/usr/bin/env lua
-- Cross-language codec tests (Lua)
-- Run from test/lua: lua codec_test.lua

dofile("ByteArray.lua")
dofile("protoMsg.lua")

local encode_ba = ByteArray()

local function hex_to_bytes(hex)
   local t = {}
   for i = 1, #hex, 2 do
      t[#t + 1] = string.char(tonumber(hex:sub(i, i + 1), 16))
   end
   return table.concat(t)
end

local function bytes_to_hex(s)
   return (s:gsub('.', function(c)
      return string.format('%02x', string.byte(c))
   end))
end

local function decode_body(msgId, body)
   local ba = ByteArray()
   ba.setBytes(body)
   if msgId == 2 then
      local m = phoneNumber()
      m:decode(ba)
   elseif msgId == 37 then
      local m = tbinary()
      m:decode(ba)
   elseif msgId == 60 then
      local m = tbytes()
      m:decode(ba)
   elseif msgId == 61 then
      local m = tbytesmap()
      m:decode(ba)
   elseif msgId == 38 then
      local m = tmap()
      m:decode(ba)
   elseif msgId == 39 then
      local m = toneof()
      m:decode(ba)
   else
      error('unsupported msgId ' .. tostring(msgId))
   end
end

local function encode_body(_msgId, setup)
   encode_ba.reset()
   setup(encode_ba)
   return encode_ba.getBytes()
end

local function round_trip()
   local pn = phoneNumber()
   pn.number = test()
   pn.number.aa = 'hello'
   pn.type = 100
   local body = encode_body(2, function(ba) pn:encode(ba) end)
   decode_body(2, body)
   print('  [lua round-trip] phoneNumber_simple ok')

   local tm = tmap()
   tm.attrs = { a = 1 }
   tm.names = { [1] = 'x' }
   tm.phones = {}
   body = encode_body(38, function(ba) tm:encode(ba) end)
   decode_body(38, body)
   print('  [lua round-trip] tmap_full ok')

   local to = toneof()
   to.reason = 1
   to.item = { 1, 100 }
   to.item2 = nil
   to.tip = 'hi'
   body = encode_body(39, function(ba) to:encode(ba) end)
   decode_body(39, body)
   print('  [lua round-trip] toneof_gold_nil ok')

   -- bytes: 与 binary 同构, 仅长度前缀 16 -> 32 位
   local tb = tbytes()
   tb.data = '\1\2\3'
   tb.chunks = { '\4\5', '\6' }
   body = encode_body(60, function(ba) tb:encode(ba) end)
   -- 4+3 + 2 + (4+2) + (4+1)
   assert(#body == 20, 'tbytes body size ' .. #body)
   decode_body(60, body)
   print('  [lua round-trip] tbytes_basic ok')

   -- map<string,bytes> + oneof 里的 bytes 分支（进 vectors，所以 map 只用 1 项）
   local tbm = tbytesmap()
   tbm.blobs = { k1 = '\10\20' }
   tbm.code = 7
   tbm.payload = { 2, '\30\40\50' }      -- tag 2 = blob
   body = encode_body(61, function(ba) tbm:encode(ba) end)
   -- map: 2 + (2+2) + (4+2) = 12 | code: 4 | oneof: 1 + (4+3) = 8
   assert(#body == 24, 'tbytesmap body size ' .. #body)
   decode_body(61, body)
   print('  [lua round-trip] tbytesmap_basic ok')
end

-- map<string,bytes> 与 oneof 里的 bytes 分支：多元素 map + 三种 oneof 形态。
-- 不进 vectors：Lua 的 map 遍历顺序（pairs）与其他语言不同，多元素无法逐字节比。
local function bytesmap_multi()
   local blobs = { b = '\1\2', a = '', c = '\3\4\5\6' }
   for _, payload in ipairs({ { 2, '\9\8\7' }, { 1, 42 }, nil }) do
      local m = tbytesmap()
      m.blobs = blobs
      m.code = 7
      m.payload = payload
      local body = encode_body(61, function(ba) m:encode(ba) end)
      decode_body(61, body)
   end
   print('  [lua bytesmap] map 3 项 + oneof(num/blob/nil) ok')
end

-- bytes 的 32 位前缀要突破 string/binary 的 65535 上限（不进 vectors, 避免 hex 体积）
local function bytes_over16()
   local big = string.rep('\0\255', 35000)   -- 70000 B
   local tb = tbytes()
   tb.data = big
   tb.chunks = { big, '' }
   local body = encode_body(60, function(ba) tb:encode(ba) end)
   -- (4+70000) + 2 + (4+70000) + (4+0)
   assert(#body == 140014, 'bytes>65535 size ' .. #body)
   assert(#tb.data == 70000)
   print('  [lua bytes>65535] ' .. #body .. ' B ok')
end

local function load_vectors()
   local path = '../vectors/codec_vectors.json'
   local f = io.open(path, 'r')
   if not f then
      print('  [lua vectors] skip: ' .. path .. ' not found')
      return
   end
   local content = f:read('*a')
   f:close()
   for name, bodyHex, msgId in content:gmatch('"name": "([%w_]+)".-"body_hex": "([0-9a-f]+)".-"msgId": (%d+)') do
      decode_body(tonumber(msgId), hex_to_bytes(bodyHex))
      print('  [lua decode erl vector] ' .. name .. ' ok')
   end
end

local function export_cross()
   local m = toneof()
   m.reason = 0
   m.item = nil
   m.item2 = nil
   m.tip = ''
   local body = encode_body(39, function(ba) m:encode(ba) end)
   local hex = bytes_to_hex(body)
   local out = '../vectors/cross_lua_toneof_all_null.json'
   local f = assert(io.open(out, 'w'))
   f:write(string.format('{\n  "name": "toneof_all_null",\n  "msgId": 39,\n  "body_hex": "%s"\n}\n', hex))
   f:close()
   print('  [lua export cross] ' .. out)
end

print('codec_test.lua')
round_trip()
bytes_over16()
bytesmap_multi()
load_vectors()
export_cross()
print('codec_test.lua: all ok')
