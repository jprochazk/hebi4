local function main()
  local sum = 0
  for round = 0, 99999 do
    local a = 0
    local b = 1
    for i = 0, 49 do
      local next_val = a + b
      a = b
      b = next_val
    end
    sum = sum + a
  end
  return sum
end

print(main())
