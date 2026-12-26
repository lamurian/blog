-- Runs last. Fits Quarto's Markdown to this site: inline math in \( \), the
-- only inline delimiter hugo.toml accepts, links from the site root as written
-- (Quarto makes them relative to the file), figures with a visible caption and
-- their own alt text (Quarto puts the caption in the alt attribute), and square
-- brackets in text (Pandoc writes \[, which hugo.toml reads as display math).
--
-- It also turns the components into Hugo shortcodes; the look of each is in
-- layouts/_partials/lectures/component-*.html. An author writes fenced divs
-- (walkthrough, result, formula, keynumber, deeper, takeaway). The code of the
-- chunks and what they printed go into drawers: one at the end of each section,
-- and one in each walkthrough or "Going deeper" box. Captioned tables get a
-- figure. chunks.lua has checked the divs.

local function chunks()
  local dir = pandoc.path.directory(quarto.doc.input_file)
  local file = io.open(pandoc.path.join({ dir, "chunks.json" }))
  if not file then
    return {}
  end
  local data = quarto.json.decode(file:read("a"))
  file:close()
  return data.chunks
end

local function escape(s)
  return (s:gsub("&", "&amp;"):gsub("<", "&lt;"):gsub(">", "&gt;"):gsub('"', "&quot;"))
end

-- Stops the render, as fail() does in chunks.lua.
local function fail(message)
  local chapter = pandoc.path.make_relative(quarto.doc.input_file, quarto.project.directory)
  io.stderr:write("\n" .. chapter .. ": " .. message .. "\n\n")
  os.exit(1)
end

-- Quarto only warns about a reference to a label that is not there and writes a
-- bold ?@label. It never reads one in a title, which stays a citation.
local function check_references(doc)
  local function unresolved(label)
    fail("the reference @" .. label .. " leads nowhere: check the label, and keep "
      .. "references out of titles")
  end
  doc:walk({
    Strong = function(el)
      local label = pandoc.utils.stringify(el):match("^%?@(.+)$")
      if label then
        unresolved(label)
      end
    end,
    Cite = function(el)
      for _, citation in ipairs(el.citations) do
        local kind = citation.id:match("^(%a+)%-")
        if kind == "fig" or kind == "tbl" or kind == "sec" or kind == "eq" then
          unresolved(citation.id)
        end
      end
    end,
  })
end

local known

function Math(el)
  if el.mathtype == "InlineMath" then
    return pandoc.RawInline("markdown", "\\(" .. el.text .. "\\)")
  end
end

function Str(el)
  if not el.text:find("[%[%]]") then
    return nil
  end
  local parts = pandoc.Inlines({})
  for text, bracket in (el.text .. "\0"):gmatch("([^%[%]%z]*)([%[%]%z])") do
    if text ~= "" then
      parts:insert(pandoc.Str(text))
    end
    if bracket ~= "\0" then
      parts:insert(pandoc.RawInline("html", bracket == "[" and "&#91;" or "&#93;"))
    end
  end
  return parts
end

function Link(el)
  local offset = quarto.project.offset
  if offset and offset:match("^%.%.") and el.target:sub(1, #offset + 1) == offset .. "/" then
    el.target = el.target:sub(#offset + 1)
    return el
  end
end

function RawInline(el)
  local id = el.format == "html" and el.text:match('^<img [^>]*id="(fig%-[^"]+)"')
  if not id then
    return nil
  end
  known = known or chunks()
  local chunk = assert(known[id], "no chunk for figure " .. id)
  local number = el.text:match('alt="(Figure[^:"]*):')
  return pandoc.RawInline("html", string.format(
    '<figure id="%s">\n<img src="%s" alt="%s" loading="lazy">\n<figcaption>%s: %s</figcaption>\n</figure>',
    id, chunk.figure, escape(chunk.alt), assert(number), escape(chunk.caption)))
end

-- Hugo reads shortcodes even in code. This keeps them as written, like
-- EscapeShortcodes in internal/text.
local function opening(s, from)
  local a, b = s:find("{{<", from, true), s:find("{{%", from, true)
  if a and b then
    return math.min(a, b)
  end
  return a or b
end

local function literal(s)
  local out, from = {}, 1
  for i in function() return opening(s, from) end do
    local open = s:sub(i, i + 2)
    local mark = open:sub(3) == "<" and ">" or "%"
    local stop, again = s:find(mark .. "}}", i + 3, true), opening(s, i + 3)
    out[#out + 1] = s:sub(from, i - 1)
    if stop and not (again and again < stop) then
      out[#out + 1] = open .. "/*" .. s:sub(i + 3, stop - 1) .. "*/" .. mark .. "}}"
      from = stop + 3
    else
      -- Never closed: a zero-width space between the braces.
      out[#out + 1] = "{\u{200b}" .. open:sub(2)
      from = i + 3
    end
  end
  out[#out + 1] = s:sub(from)
  return table.concat(out)
end

local function escape_code(el)
  el.text = literal(el.text)
  return el
end

-- A title is rendered a second time by its partial, which would read an
-- escaped shortcode again, so there the braces are always broken apart.
local function broken(el)
  el.text = el.text:gsub("{{([<%%])", "{\u{200b}{%1")
  return el
end

-- A comma or full stop after a short formula must not wrap to a line of its
-- own. A long formula is left to break, so that it stays inside a phone.
local function glued(inlines)
  local out, rest = pandoc.Inlines({}), nil
  for i, el in ipairs(inlines) do
    if rest then
      el, rest = pandoc.Str(rest), nil
    end
    local formula = el.t == "RawInline" and el.text:match("^\\%(") and #el.text <= 40
    local after = formula and inlines[i + 1]
    local mark, left = "", ""
    if after and after.t == "Str" then
      mark, left = after.text:match("^([.,;:!?)]*)(.*)$")
    end
    if mark ~= "" then
      out:extend({
        pandoc.RawInline("html", '<span class="lc-nowrap">'),
        el,
        pandoc.Str(mark),
        pandoc.RawInline("html", "</span>"),
      })
      rest = left
    elseif not (el.t == "Str" and el.text == "") then
      out:insert(el)
    end
  end
  return out
end

-- An attribute such as a title is Markdown too: math in $ $, code, emphasis.
local function inline_markdown(text)
  -- The "x " keeps a title such as "1. Why?" from being read as a list.
  local inlines = pandoc.read("x " .. text, "markdown+tex_math_single_backslash").blocks[1].content
  inlines:remove(1)
  inlines:remove(1)
  return inlines:walk({ Math = Math, Str = Str, Code = broken }):walk({ Inlines = glued })
end

-- A partial gets the parts of its component in order, split at this line.
local function slot()
  return pandoc.RawBlock("markdown", "<!--slot-->")
end

local function shortcode(name, blocks, params)
  local out = pandoc.Blocks({
    pandoc.RawBlock("markdown", "{{% lectures/" .. name .. (params or "") .. " %}}"),
  })
  out:extend(blocks)
  out:insert(pandoc.RawBlock("markdown", "{{% /lectures/" .. name .. " %}}"))
  return out
end

-- A drawer holds the code of one section (up to the next ## heading) or of one
-- box. `code` is set once it holds code; `boxes` names the boxes that have run
-- code of their own since it began.
local function new_drawer()
  return { items = pandoc.Blocks({}), code = false, boxes = {} }
end

-- A chunk, between the markers of chunks.lua: what it drew and its tables stay
-- on the page, its code and what it printed, in order, go into the drawer.
local function chunk(blocks, drawer, shown)
  local echoed = false
  blocks:walk({
    CodeBlock = function(el)
      echoed = echoed or el.classes:includes("cell-code")
    end,
  })
  if not echoed then
    shown:extend(blocks)
    return
  end
  local function sort(list)
    for _, block in ipairs(list) do
      if block.t == "CodeBlock" then
        drawer.items:insert(block)
        drawer.code = true
      elseif block.t == "Div" and block.classes:find_if(function(c) return c:match("^cell%-output") end) then
        sort(block.content)
      else
        shown:insert(block)
      end
    end
  end
  sort(blocks)
end

local boxed

-- Returns the blocks without the code of their chunks, which goes into drawer,
-- also from inside a list, a quote or a box without a drawer of its own.
local function take(blocks, drawer)
  local out, cell = pandoc.Blocks({}), nil
  for _, block in ipairs(blocks) do
    local marker = block.t == "RawBlock" and block.format == "lectures" and block.text
    if marker == "cell" then
      cell = pandoc.Blocks({})
    elseif marker then
      chunk(cell, drawer, out)
      cell = nil
    elseif cell then
      cell:insert(block)
    else
      local class = block.t == "Div" and block.classes[1]
      if class == "walkthrough" or class == "deeper" then
        boxed(block, drawer)
      elseif block.t == "Div" or block.t == "BlockQuote" then
        block.content = take(block.content, drawer)
      elseif block.t == "OrderedList" or block.t == "BulletList" then
        local items = block.content
        for i, item in ipairs(items) do
          items[i] = take(item, drawer)
        end
        block.content = items
      elseif block.t == "DefinitionList" then
        local items = block.content
        for _, item in ipairs(items) do
          for i, definition in ipairs(item[2]) do
            item[2][i] = take(definition, drawer)
          end
        end
        block.content = items
      end
      -- A quote that held only a chunk is left out.
      if block.t ~= "BlockQuote" or pandoc.utils.stringify(block) ~= "" then
        out:insert(block)
      end
    end
  end
  return out
end

-- A chunk between two steps splits their list, which would restart the numbers.
local function joined(blocks)
  local out = pandoc.Blocks({})
  for _, block in ipairs(blocks) do
    local last = out[#out]
    if block.t == "OrderedList" and last and last.t == "OrderedList" then
      local items = last.content
      for _, item in ipairs(block.content) do
        items[#items + 1] = item
      end
      last.content = items
    else
      out:insert(block)
    end
  end
  return out
end

-- A walkthrough or "Going deeper" box keeps its code in its own drawer. Where
-- it runs after code of the drawer around it, a line there names the box, so
-- that the code still runs when copied from the top.
function boxed(div, outer)
  local own = new_drawer()
  div.content = joined(take(div.content, own))
  local ran = own.boxes
  if own.code then
    div.content:insert(pandoc.Div(own.items, { class = "lc-code" }))
    ran = { div.attributes.title }
  end
  for _, title in ipairs(ran) do
    outer.boxes[#outer.boxes + 1] = title
    if outer.code then
      outer.items:insert(pandoc.Div({ pandoc.Plain(inline_markdown(title)) }, { class = "lc-then" }))
    end
  end
end

-- One drawer at the end of each section, the part before the first heading
-- included.
local function drawers(blocks)
  local out, section = pandoc.Blocks({}), pandoc.Blocks({})
  local function close()
    local drawer = new_drawer()
    out:extend(take(section, drawer))
    if drawer.code then
      out:insert(pandoc.Div(drawer.items, { class = "lc-code" }))
    end
    section = pandoc.Blocks({})
  end
  for _, block in ipairs(blocks) do
    if block.t == "Header" and block.level <= 2 then
      close()
    end
    section:insert(block)
  end
  close()
  return out
end

local function captioned(tables, caption, id)
  local content = pandoc.Blocks({})
  content:extend(tables)
  content:insert(slot())
  -- The partial renders the caption a second time, like a title.
  content:insert(pandoc.Plain(caption:walk({ Code = broken })))
  return pandoc.Div(content, { id = id or "", class = "lc-table" })
end

-- A table labelled tbl-..., which Quarto writes as a raw div around the table
-- and its numbered caption.
local function labelled_tables(blocks)
  local out, id, tables, caption = pandoc.Blocks({}), nil, nil, nil
  for _, block in ipairs(blocks) do
    local raw = block.t == "RawBlock" and block.format == "html" and block.text
    if raw and raw:match('^<div id="tbl%-') then
      id = raw:match('^<div id="([^"]+)"')
      tables, caption = pandoc.Blocks({}), pandoc.Inlines({})
    elseif id and raw and raw:match("^</div>") then
      out:insert(captioned(tables, caption, id))
      id = nil
    elseif not id then
      out:insert(block)
    elseif block.t == "Plain" or block.t == "Para" then
      caption:extend(block.content)
    else
      tables:insert(block)
    end
  end
  assert(not id, "a table div was not closed")
  return out
end

-- A table with a caption of its own, from tbl-cap without a label, from
-- kable(caption = ) or written under a Markdown table.
local function captioned_table(el)
  if #el.caption.long == 0 then
    return nil
  end
  local caption = pandoc.utils.blocks_to_inlines(el.caption.long)
  el.caption.long = pandoc.Blocks({})
  return captioned({ el }, caption)
end

-- A table fills the column; a wide one scrolls in a box of its own.
local function scrolled(el)
  return {
    pandoc.RawBlock("markdown", '<div class="table-scroll">'),
    el,
    pandoc.RawBlock("markdown", "</div>"),
  }
end

-- Hugo drops the indentation of a list or a quote in what a shortcode writes,
-- which would break it apart, so captioned tables move after it.
local function lifted(blocks)
  local out = pandoc.Blocks({})
  for _, block in ipairs(blocks) do
    local moved = pandoc.Blocks({})
    if block.t == "OrderedList" or block.t == "BulletList" or block.t == "DefinitionList"
      or block.t == "BlockQuote" then
      block = block:walk({
        Div = function(div)
          if div.classes[1] == "lc-table" then
            moved:insert(div)
            return {}
          end
        end,
      })
    end
    out:insert(block)
    out:extend(moved)
  end
  return out
end

-- In a walkthrough, the formula and then the code fold at the bottom.
local function folds_last(div)
  if not div.classes:includes("walkthrough") then
    return nil
  end
  local body, formulas, code = pandoc.Blocks({}), pandoc.Blocks({}), pandoc.Blocks({})
  for _, block in ipairs(div.content) do
    local class = block.t == "Div" and block.classes[1]
    if class == "formula" then
      formulas:insert(block)
    elseif class == "lc-code" then
      code:insert(block)
    else
      body:insert(block)
    end
  end
  body:extend(formulas)
  body:extend(code)
  div.content = body
  return div
end

local walkthroughs = 0

local function components(div)
  local name = div.classes[1]
  if name == "lc-code" then
    return shortcode("code", div.content)
  elseif name == "lc-then" then
    return shortcode("then", div.content)
  elseif name == "lc-table" then
    local id = div.identifier ~= "" and ' id="' .. div.identifier .. '"'
    return shortcode("table", div.content, id or "")
  elseif name == "result" or name == "formula" or name == "takeaway" then
    return shortcode(name, div.content)
  elseif name ~= "walkthrough" and name ~= "deeper" and name ~= "keynumber" then
    return nil
  end
  local heading = div.attributes.title or div.attributes.value
  local content = pandoc.Blocks({ pandoc.Plain(inline_markdown(heading)), slot() })
  content:extend(div.content)
  local params
  if name == "walkthrough" then
    walkthroughs = walkthroughs + 1
    params = ' id="' .. walkthroughs .. '"'
  end
  return shortcode(name, content, params)
end

-- Runs after the functions above have seen every element.
function Pandoc(doc)
  doc.blocks = drawers(doc.blocks) -- top level only: it goes into boxes itself
  doc = doc:walk({ Blocks = labelled_tables })
  doc = doc:walk({ Table = captioned_table })
  doc = doc:walk({ Table = scrolled })
  doc = doc:walk({ Inlines = glued })
  doc = doc:walk({ CodeBlock = escape_code, Code = escape_code })
  doc = doc:walk({ Blocks = lifted })
  doc = doc:walk({ Div = folds_last })
  doc = doc:walk({ Div = components })
  check_references(doc)
  return doc
end
