local function make_tree(depth)
  if depth == 0 then
    return { left = nil, right = nil }
  else
    return { left = make_tree(depth - 1), right = make_tree(depth - 1) }
  end
end

local function check_tree(node)
  if node.left == nil then
    return 1
  else
    return 1 + check_tree(node.left) + check_tree(node.right)
  end
end

local function main()
  local total = 0
  for round = 1, 8 do
    local tree = make_tree(13)
    total = total + check_tree(tree)
  end
  return total
end

print(main())
