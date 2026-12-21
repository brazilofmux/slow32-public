-- errors raised in metamethods that tiered functions call out to
local p = setmetatable({}, {__index = function(t, k)
  if k == 3 then error("boom at " .. k) end
  return k * 10 end})
for round = 1, 3 do
  print(pcall(function() local s = 0 for i, v in ipairs(p) do s = s + v end return s end))
end
-- a comparator error during table.sort (lua_compare -> __lt)
local mt = {__lt = function(a, b) if a.v == 7 then error("cmp " .. a.v) end return a.v < b.v end}
local xs = {}
for i = 1, 20 do xs[i] = setmetatable({v = (i * 7) % 20}, mt) end
print(pcall(table.sort, xs, function(a, b) return a < b end))
-- nested: a metamethod that itself goes through ipairs on another proxy
local q = setmetatable({}, {__index = function(t, k)
  if k > 4 then return nil end
  local s = 0 for _, v in ipairs(p) do s = s + v if s > 20 then break end end
  return s + k end})
local n = 0 for _, v in ipairs(q) do n = n + v end
print("nested", n)
-- an error two tier levels down, caught between them
local r = setmetatable({}, {__index = function(t, k)
  if k > 3 then return nil end
  local ok, e = pcall(function() for _, v in ipairs(p) do end end)
  return (ok and 1 or 2) * k end})
local m = 0 for _, v in ipairs(r) do m = m + v end
print("caught between", m)
print("end")
