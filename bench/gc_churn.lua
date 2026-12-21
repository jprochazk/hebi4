local function main()
  local ring = {}
  for i = 1, 64 do
    ring[i] = false
  end

  local checksum = 0
  for i = 0, 149999 do
    local pair = { i, i + 1 }
    local obj = { x = pair[1], y = pair[2] }
    local f = function(d) return obj.x + obj.y + d end
    local slot = (i % 64) + 1
    ring[slot] = obj
    checksum = checksum + f(1)
  end

  for i = 1, 64 do
    checksum = checksum + ring[i].x
  end

  return checksum
end

print(main())
