-- Calls through pointers from functions of the DBT's own tier: Lua's C
-- functions, string.format among them, which the tier leaves to the
-- blocks, and comparisons table.sort calls back.
local parts = {}
for i = 1, 2000 do parts[#parts + 1] = string.format("%d:%x:%s", i, i * i, tostring(i % 7 == 0)) end
print(#table.concat(parts, ","))
local t = {}
for i = 1, 3000 do t[i] = (i * 7919) % 3001 end
table.sort(t, function(a, b) return a > b end)
print(t[1], t[1500], t[3000])
local words = {}
for w in ("the quick brown fox jumps over the lazy dog"):gmatch("%a+") do words[#words + 1] = w:upper() end
print(table.concat(words, " "))
print(select("#", pcall(error, "x")), math.max(3, 9, 4), ("abc"):rep(3, "-"))
