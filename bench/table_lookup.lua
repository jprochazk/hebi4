local function main()
  local t = { a = 1, b = 2, c = 3, d = 4, e = 5 }
  local k = "c"
  local sum = 0

  for i = 0, 999999 do
    t.a = t.a + 1
    t[k] = t[k] + 1
    sum = sum + t.a + t.b + t.c + t.d + t.e
  end

  return sum
end

print(main())
