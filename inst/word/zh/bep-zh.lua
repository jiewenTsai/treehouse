-- treehouse: Chinese manuscript layout for Word, after the journal's
-- style guide. Runs after Quarto has numbered figures and tables
-- (at: post-render). It
--   1. marks references with Chinese titles or names, runs citeproc
--      with the bep-zh style, then fixes in-text forms (A 與 B（年）,
--      A 等人（年）),
--   2. numbers headings: level 1 none, level 2 （一）, level 3 1.,
--      level 4 （1） run into its paragraph and ending in 。,
--   3. moves every figure and table before the references, one per page,
--      with the number (bold) and title on two lines above it,
--   4. puts the Chinese title, abstract and keywords on the first page
--      and the English ones on the last page.
-- Metadata it reads: title, abstract, keywords, title-en, abstract-en,
-- keywords-en.

local stringify = pandoc.utils.stringify
local PAGE = pandoc.RawBlock("openxml", '<w:p><w:r><w:br w:type="page"/></w:r></w:p>')

local function has_cjk(s)
  -- CJK punctuation and ideographs (UTF-8 lead bytes E3-E9) and
  -- full-width forms such as （ ） ， (lead byte EF)
  return s and s:find("[\227-\233\239][\128-\191][\128-\191]") ~= nil
end

local function styled(style, inlines)
  return pandoc.Div({ pandoc.Para(inlines) }, { ["custom-style"] = style })
end

---------------------------------------------------------------- citations

local function ref_text(r)
  local parts = { stringify(r.title or ""), stringify(r["container-title"] or "") }
  for _, role in ipairs({ "author", "editor" }) do
    for _, n in ipairs(r[role] or {}) do
      parts[#parts + 1] = stringify(n.literal or "") .. stringify(n.family or "")
    end
  end
  return table.concat(parts, " ")
end

local function do_citations(doc)
  local ok, refs = pcall(pandoc.utils.references, doc)
  if not ok or #refs == 0 then return doc end
  local zh = {}
  for _, r in ipairs(refs) do
    if has_cjk(ref_text(r)) then
      r.language = "zh-TW"; zh[r.id] = true
    else
      r.language = nil
    end
  end
  -- a page locator on a Chinese item: "p. 5" becomes "頁 5"
  doc = doc:walk({ Cite = function(c)
    for _, ct in ipairs(c.citations) do
      if zh[ct.id] and #ct.suffix > 0 then
        local s = stringify(ct.suffix)
        local s2 = s:gsub("^,?%s*pp?%.%s*", ", 頁 ")
        if s2 ~= s then ct.suffix = pandoc.Inlines(s2) end
      end
    end
    return c
  end })
  local lang = doc.meta.lang
  doc.meta.references = refs
  doc.meta.bibliography = nil
  doc.meta.lang = "zh-TW-u-co-stroke"   -- sort Chinese names by stroke count
  doc = pandoc.utils.citeproc(doc)
  doc.meta.lang = lang
  doc.meta.references = nil
  doc.meta.nocite = nil
  -- in-text forms; the Cite elements become plain text so that a later
  -- citeproc pass has nothing left to redo
  doc = doc:walk({ Cite = function(c)
    local s = stringify(c.content)
    s = s:gsub("([\227-\233][\128-\191][\128-\191]) 等人", "%1等人")
    if c.citations[1].mode == "AuthorInText" then
      local name, rest = s:match("^(.-)%s*(（.*）)$")
      if name then
        if zh[c.citations[1].id] then
          local _, n = name:gsub("、", "")
          if n == 1 then name = name:gsub("、", "與") end
        else
          name = name:gsub(" & ", " 與 "):gsub(" and ", " 與 "):gsub(" et al%.", " 等人")
        end
        s = name .. rest
      end
    end
    return pandoc.Str(s)
  end })
  return doc
end

----------------------------------------------------------------- headings

local NUM = { "一", "二", "三", "四", "五", "六", "七", "八", "九", "十" }
local function zh_num(n)
  if n <= 10 then return NUM[n] end
  if n < 20 then return "十" .. NUM[n - 10] end
  local t, u = math.floor(n / 10), n % 10
  return NUM[t] .. "十" .. (u > 0 and NUM[u] or "")
end

local function already_numbered(s)
  return s:match("^（") or s:match("^%(") or s:match("^%d+%.") or s:match("^[一二三四五六七八九十]+、")
end

local function number_headings(blocks)
  local c = { 0, 0, 0 }
  local out = {}
  local i = 1
  while i <= #blocks do
    local b = blocks[i]
    if b.t == "Header" and b.level >= 2 and b.level <= 4 and not b.classes:includes("unnumbered")
       and not already_numbered(stringify(b.content)) then
      local k = b.level - 1
      c[k] = c[k] + 1
      for j = k + 1, 3 do c[j] = 0 end
      local prefix = (k == 1 and ("（" .. zh_num(c[1]) .. "）"))
                  or (k == 2 and (c[2] .. ". "))
                  or ("（" .. c[3] .. "）")
      local title = pandoc.Inlines(prefix) .. b.content
      if b.level == 4 then
        local runin = { pandoc.Strong(title .. pandoc.Inlines("。")) }
        local nxt = blocks[i + 1]
        if nxt and nxt.t == "Para" then
          out[#out + 1] = styled("Heading4RunIn", pandoc.Inlines(runin) .. nxt.content)
          i = i + 1
        else
          out[#out + 1] = styled("Heading4RunIn", runin)
        end
      else
        b.content = title
        out[#out + 1] = b
      end
    else
      if b.t == "Header" and b.level == 1 then c = { 0, 0, 0 } end
      out[#out + 1] = b
    end
    i = i + 1
  end
  return out
end

------------------------------------------------------------------- floats

local function is_float(d)
  return d.t == "Div" and (d.identifier:match("^fig%-") or d.identifier:match("^tbl%-"))
end

-- The float inside a block, or nil. Quarto wraps a float in a one-cell
-- layout table for Word, and a code cell (Mermaid, R) in one or two Divs.
local function float_div(b, depth)
  depth = depth or 0
  if depth > 4 or b == nil then return nil end
  if is_float(b) then return b end
  if b.t == "Div" and #b.content == 1 then return float_div(b.content[1], depth + 1) end
  if b.t == "Table" and #b.bodies == 1 and #b.bodies[1].body == 1 then
    local row = b.bodies[1].body[1]
    if #row.cells == 1 and #row.cells[1].contents == 1 then
      return float_div(row.cells[1].contents[1], depth + 1)
    end
  end
  return nil
end

-- text width on A4 with 3.17 cm margins is about 5.77 in
local MAX_IN = 5.7
local function inches(v)
  if not v then return nil end
  local n, u = v:match("^([%d%.]+)%s*(%a*)$")
  n = tonumber(n)
  if not n then return nil end
  if u == "in" then return n elseif u == "cm" then return n / 2.54
  elseif u == "mm" then return n / 25.4 elseif u == "px" or u == "" then return n / 96 end
  return nil
end
local function fit_images(blk)
  return blk:walk({ Image = function(img)
    local w = inches(img.attributes.width)
    if w and w > MAX_IN then
      img.attributes.width = MAX_IN .. "in"
      img.attributes.height = nil
    end
    return img
  end })
end

local function is_caption(blk)
  if blk.t ~= "Para" then return false end
  for _, x in ipairs(blk.content) do
    if x.t == "RawInline" and x.text:find("Caption") then return true end
  end
  return false
end

-- in_text: the float stays where it is, without a page break
local function rebuild_float(d, in_text)
  local label, title, body = {}, {}, {}
  for _, blk in ipairs(d.content) do
    if is_caption(blk) and #label == 0 then
      local seen = false
      for _, x in ipairs(blk.content) do
        if x.t == "RawInline" then
          -- the caption's own paragraph settings
        elseif not seen and x.t == "Str" and (x.text == ":" or x.text == "：" or x.text:match("[:：]$")) then
          local t = x.text:gsub("[:：]$", "")
          if #t > 0 then label[#label + 1] = pandoc.Str(t) end
          seen = true
        elseif not seen then
          label[#label + 1] = x
        elseif not (#title == 0 and x.t == "Space") then
          title[#title + 1] = x
        end
      end
      if not seen then title, label = label, {} end
    else
      body[#body + 1] = blk
    end
  end
  local out = in_text and {} or { PAGE }
  if #label > 0 then
    out[#out + 1] = styled(in_text and "FloatLabelText" or "FloatLabel", { pandoc.Strong(label) })
  end
  if #title > 0 then out[#out + 1] = styled("FloatTitle", title) end
  for _, blk in ipairs(body) do out[#out + 1] = fit_images(blk) end
  return out
end

local function is_spacer(b)
  return b and b.t == "Para" and #b.content == 1 and b.content[1].t == "Str"
         and b.content[1].text:match("^%s*$")
end

local function is_refs_heading(b)
  if b.t ~= "Header" or b.level ~= 1 then return false end
  local s = stringify(b.content)
  return b.identifier == "references" or s == "參考文獻" or s == "References"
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

-- floatsintext: true (the apaquarto option): each float after the paragraph
-- that first refers to it; otherwise all go before the references, one per page
local function floats_in_text(blocks)
  -- without the empty paragraph Quarto leaves after each float
  local kept = {}
  for i, b in ipairs(blocks) do
    if not (is_spacer(b) and i > 1 and float_div(blocks[i - 1])) then kept[#kept + 1] = b end
  end
  return place_in_text(kept, float_div, function(d, b)
    local out = rebuild_float(d, true)
    out[#out + 1] = pandoc.Para({})
    return out
  end)
end

local function move_floats(blocks)
  local floats, rest = {}, {}
  local i = 1
  while i <= #blocks do
    local d = float_div(blocks[i])
    if d then
      for _, x in ipairs(rebuild_float(d)) do floats[#floats + 1] = x end
      if is_spacer(blocks[i + 1]) then i = i + 1 end
    else
      rest[#rest + 1] = blocks[i]
    end
    i = i + 1
  end
  if #floats == 0 then return blocks end
  local at = #rest + 1
  for j, b in ipairs(rest) do
    if is_refs_heading(b) or (b.t == "Div" and b.identifier == "refs") then at = j; break end
  end
  local out = {}
  for j = 1, at - 1 do out[#out + 1] = rest[j] end
  for _, x in ipairs(floats) do out[#out + 1] = x end
  if at <= #rest then out[#out + 1] = PAGE end
  for j = at, #rest do out[#out + 1] = rest[j] end
  return out
end

------------------------------------------------------------ front and back

local function meta_blocks(v)
  if v == nil then return {} end
  if pandoc.utils.type(v) == "Blocks" then return v end
  if pandoc.utils.type(v) == "Inlines" then return { pandoc.Para(v) } end
  return { pandoc.Para(pandoc.Inlines(stringify(v))) }
end

local function meta_list(v)
  local out = {}
  if v == nil then return out end
  if pandoc.utils.type(v) == "List" then
    for _, x in ipairs(v) do out[#out + 1] = stringify(x) end
  else
    out[1] = stringify(v)
  end
  return out
end

local function as_style(blocks, style)
  local out = {}
  for _, b in ipairs(blocks) do
    if b.t == "Para" or b.t == "Plain" then out[#out + 1] = styled(style, b.content)
    else out[#out + 1] = b end
  end
  return out
end

local function front_back(doc)
  local m = doc.meta
  local front, back = {}, {}
  if m.title then front[#front + 1] = styled("Title", pandoc.Inlines(stringify(m.title))) end
  if m.abstract then
    front[#front + 1] = styled("AbstractTitle", pandoc.Inlines("摘要"))
    for _, b in ipairs(as_style(meta_blocks(m.abstract), "Abstract")) do front[#front + 1] = b end
  end
  local kw = meta_list(m.keywords)
  if #kw > 0 then front[#front + 1] = styled("Keywords", { pandoc.Strong(pandoc.Inlines("關鍵詞：")), pandoc.Str(table.concat(kw, "、")) }) end
  if #front > 0 then front[#front + 1] = PAGE end

  local te, ae, ke = m["title-en"], m["abstract-en"], meta_list(m["keywords-en"])
  if te or ae or #ke > 0 then
    back[#back + 1] = PAGE
    if te then back[#back + 1] = styled("TitleEN", pandoc.Inlines(stringify(te))) end
    if ae then
      back[#back + 1] = styled("AbstractTitle", pandoc.Inlines("Abstract"))
      for _, b in ipairs(as_style(meta_blocks(ae), "Abstract")) do back[#back + 1] = b end
    end
    if #ke > 0 then
      back[#back + 1] = styled("Keywords", { pandoc.Emph(pandoc.Inlines("Keywords:")), pandoc.Space(), pandoc.Str(table.concat(ke, ", ")) })
    end
  end
  for _, k in ipairs({ "title", "subtitle", "abstract", "keywords", "author", "date",
                       "title-en", "abstract-en", "keywords-en", "abstract-title" }) do
    m[k] = nil
  end
  return front, back
end

---------------------------------------------------------------- spacing

-- A space typed to end a citation key (@key 比較) is not wanted next to
-- Chinese text or full-width brackets.
local function ends_wide(x) return x and x.t == "Str" and has_cjk(x.text:sub(-3)) end
local function starts_wide(x) return x and x.t == "Str" and has_cjk(x.text:sub(1, 3)) end
local function tidy_spaces(inl)
  local out = pandoc.Inlines({})
  for i, x in ipairs(inl) do
    if x.t == "Space" and ends_wide(inl[i - 1]) and starts_wide(inl[i + 1])
       and (inl[i - 1].text:sub(-3) == "）" or inl[i + 1].text:sub(1, 3) == "（") then
      -- drop it
    else
      out:insert(x)
    end
  end
  return out
end

------------------------------------------------------------------- main

function Pandoc(doc)
  doc = do_citations(doc)
  doc = doc:walk({ Inlines = tidy_spaces })
  local blocks = number_headings(doc.blocks)
  local fit = doc.meta.floatsintext
  if fit == true or (fit and stringify(fit) == "true") then
    blocks = floats_in_text(blocks)
  else
    blocks = move_floats(blocks)
  end
  -- cross-references to figures and tables as plain text, not links
  blocks = pandoc.Blocks(blocks):walk({ Link = function(l)
    if l.target:match("^#fig%-") or l.target:match("^#tbl%-") then return l.content end
  end })
  local front, back = front_back(doc)
  local all = {}
  for _, b in ipairs(front) do all[#all + 1] = b end
  for _, b in ipairs(blocks) do all[#all + 1] = b end
  for _, b in ipairs(back) do all[#all + 1] = b end
  doc.blocks = pandoc.Blocks(all)
  return doc
end
