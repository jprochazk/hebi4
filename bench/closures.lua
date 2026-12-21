local function make_adder(start)
  local acc = start
  return function(delta)
    acc = acc + delta
    return acc
  end
end

local function main()
  local sum = 0
  for i = 0, 199999 do
    local f = make_adder(i)
    sum = sum + f(1) + f(2) + f(3)
  end
  return sum
end

print(main())
