local slen = string.len
local sbyte = string.byte
local tinsert = table.insert

local function main()
  local text = "the quick brown fox jumps over the lazy dog 0123456789"
  local n = slen(text)
  local acc = 0

  for round = 1, 10000 do
    local buf = {}
    for i = 1, n do
      local b = sbyte(text, i)
      tinsert(buf, b)
      acc = acc + b
    end
    acc = acc + #buf
  end

  return acc
end

print(main())
