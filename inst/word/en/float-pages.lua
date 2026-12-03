-- treehouse: one figure or table per page in an apaquarto Word file.
-- Runs after Quarto and apaquarto have laid out the floats
-- (at: post-render) and puts a page break before each of them.
local PAGE = pandoc.RawBlock("openxml", '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')

local function is_float(b)
  return b.t == "Div" and (b.identifier:match("^fig%-") or b.identifier:match("^tbl%-"))
end

local function holds_float(b, depth)
  depth = depth or 0
  if depth > 4 then return false end
  if is_float(b) then return true end
  if b.t == "Div" and #b.content >= 1 then return holds_float(b.content[1], depth + 1) end
  if b.t == "Table" and #b.bodies == 1 and #b.bodies[1].body == 1 then
    local row = b.bodies[1].body[1]
    if #row.cells == 1 and #row.cells[1].contents >= 1 then
      return holds_float(row.cells[1].contents[1], depth + 1)
    end
  end
  return false
end

function Blocks(blocks)
  local out = {}
  for _, b in ipairs(blocks) do
    if holds_float(b) then out[#out + 1] = PAGE end
    out[#out + 1] = b
  end
  return out
end
