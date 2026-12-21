local function count_primes(limit)
  local flags = {}
  for i = 1, limit do
    flags[i] = true
  end

  local p = 2
  while p * p <= limit do
    if flags[p] then
      local m = p * p
      while m <= limit do
        flags[m] = false
        m = m + p
      end
    end
    p = p + 1
  end

  local count = 0
  for i = 2, limit do
    if flags[i] then
      count = count + 1
    end
  end
  return count
end

local function main()
  local total = 0
  for r = 1, 5 do
    total = total + count_primes(100000)
  end
  return total
end

print(main())
