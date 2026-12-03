-- treehouse: one figure or table per page in an apaquarto Word file.
-- Runs after Quarto and apaquarto have laid out the floats
-- (at: post-render) and puts a page break before each of them.
-- With floatsintext: true each float goes right after the paragraph that
-- first refers to it, with no page break.
local PAGE = pandoc.RawBlock("openxml", '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')

local function is_float(b)
  return b.t == "Div" and (b.identifier:match("^fig%-") or b.identifier:match("^tbl%-"))
end

-- the float Div inside a block, or nil
local function holds_float(b, depth)
  depth = depth or 0
  if depth > 4 then return nil end
  if is_float(b) then return b end
  if b.t == "Div" and #b.content >= 1 then return holds_float(b.content[1], depth + 1) end
  if b.t == "Table" and #b.bodies == 1 and #b.bodies[1].body == 1 then
    local row = b.bodies[1].body[1]
    if #row.cells == 1 and #row.cells[1].contents >= 1 then
      return holds_float(row.cells[1].contents[1], depth + 1)
    end
  end
  return nil
end

-- The figure and table ids a block refers to, in order.
local function mentions(b)
  local ids = {}
  pandoc.Blocks({ b }):walk({ Link = function(l)
    local id = l.target:match("^#(fig%-.+)") or l.target:match("^#(tbl%-.+)")
    if id then ids[#ids + 1] = id end
  end })
  return ids
end

-- Puts each float right after the block that first refers to it; a float
-- nobody refers to stays where it was. find(b) gives the float Div inside a
-- block or nil; build(d, b) gives the blocks to put in its place.
local function place_in_text(blocks, find, build)
  local rest, floats, home, order = {}, {}, {}, {}
  for _, b in ipairs(blocks) do
    local d = find(b)
    if d and d.identifier ~= "" then
      floats[d.identifier] = build(d, b)
      home[d.identifier] = #rest
      order[#order + 1] = d.identifier
    else
      rest[#rest + 1] = b
    end
  end
  if #order == 0 then return blocks end
  local after, placed = {}, {}
  local function put(j, id)
    after[j] = after[j] or {}
    table.insert(after[j], id)
    placed[id] = true
  end
  for j, b in ipairs(rest) do
    for _, id in ipairs(mentions(b)) do
      if floats[id] and not placed[id] then put(j, id) end
    end
  end
  for _, id in ipairs(order) do
    if not placed[id] then put(home[id], id) end
  end
  local out = {}
  local function emit(j)
    for _, id in ipairs(after[j] or {}) do
      for _, x in ipairs(floats[id]) do out[#out + 1] = x end
    end
  end
  emit(0)
  for j, b in ipairs(rest) do
    out[#out + 1] = b
    emit(j)
  end
  return out
end

local function is_break(b)
  return b ~= nil and b.t == "RawBlock" and b.format == "openxml" and b.text:find('w:type="page"') ~= nil
end

-- A page break before each float, unless one is already there: apaquarto
-- puts one after each float it moves to the end.
local function breaks(blocks)
  local out = {}
  for _, b in ipairs(blocks) do
    if holds_float(b) and not is_break(out[#out]) then out[#out + 1] = PAGE end
    out[#out + 1] = b
  end
  return out
end

function Pandoc(doc)
  local fit = doc.meta.floatsintext
  if fit == true or (fit and pandoc.utils.stringify(fit) == "true") then
    doc.blocks = pandoc.Blocks(place_in_text(doc.blocks, holds_float, function(_, b) return { b } end))
    return doc
  end
  doc = doc:walk({ Blocks = function(bs) return pandoc.Blocks(breaks(bs)) end })
  -- no empty page at the end
  while is_break(doc.blocks[#doc.blocks]) do doc.blocks:remove(#doc.blocks) end
  return doc
end
