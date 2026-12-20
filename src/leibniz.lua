local f = assert(io.open("rounds.txt", "rb"))
local content = f:read("a")
f:close()

local rounds = tonumber(content)

local x = 1.0
local pi = 1.0

-- A float loop avoids an integer-to-float conversion per term on Lua 5.4.
-- Denominators 3, 5, ..., 2 * (rounds + 2) - 1 are exact doubles: rounds + 2 terms.
for d = 3.0, 2.0 * rounds + 3.0, 2.0 do
    x = -x
    pi = pi + x / d
end

pi = pi * 4.0

print(string.format("%03.16f", pi))
