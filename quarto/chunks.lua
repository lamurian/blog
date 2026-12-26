-- Runs first. Records every named chunk in chunks.json, beside the chapter, so
-- that slides.yaml can show its code, output or figure without copying it.
-- A chunk's name is its figure label (fig-...) or its "chunk" option.
-- It also checks the components of the chapter (hugo.lua), while the fenced
-- divs are still as written, and marks where each chunk with code starts and
-- ends, so that hugo.lua can move its code into a drawer.

-- Quarto only logs a Lua error and reports success, so end the render instead.
local function fail(message)
  local chapter = pandoc.path.make_relative(quarto.doc.input_file, quarto.project.directory)
  io.stderr:write("\n" .. chapter .. ": " .. message .. "\n\n")
  os.exit(1)
end

-- The components, each with the attribute it needs.
local components = {
  walkthrough = "title",
  result = false,
  formula = false,
  keynumber = "value",
  deeper = "title",
  takeaway = false,
}

-- Divs that knitr and Quarto write themselves.
local function generated(class)
  return class:match("^cell") or class:match("^quarto%-") or class == "hidden"
end

local function component(div)
  for _, class in ipairs(div.classes) do
    if components[class] ~= nil then
      return class
    end
  end
end

local function check_div(div)
  local name = component(div)
  if not name then
    for _, class in ipairs(div.classes) do
      if not generated(class) then
        fail('unknown component "' .. class .. '"; there are walkthrough, result, '
          .. "formula, keynumber, deeper and takeaway")
      end
    end
    return
  end
  if #div.classes > 1 then
    fail("a " .. name .. " takes one class, not " .. table.concat(div.classes, " and "))
  end
  local needed = components[name]
  for key in pairs(div.attributes) do
    if key ~= needed then
      fail("a " .. name .. ' takes no attribute "' .. key .. '"')
    end
  end
  if needed and (div.attributes[needed] or ""):match("^%s*$") then
    fail("a " .. name .. " needs " .. needed .. '="..."')
  end
  if #div.content == 0 then
    fail("a " .. name .. " is empty")
  end
end

-- Pandoc only warns about a fence that is never closed, and the box then takes
-- in the rest of the chapter. Fences are counted outside code blocks.
local function check_closed()
  local open, code = 0, nil
  for line in io.lines(quarto.doc.input_file) do
    local ticks = line:match("^%s*(```+)") or line:match("^%s*(~~~+)")
    if code then
      if ticks and ticks:sub(1, #code) == code and line:match("^%s*[`~]+%s*$") then
        code = nil
      end
    elseif ticks then
      code = ticks
    elseif line:match("^%s*:::+%s*$") then
      open = open - 1
    elseif line:match("^%s*:::") then
      open = open + 1
    end
  end
  if open > 0 then
    fail("a box is not closed: each ::: {...} needs a line with ::: after it")
  end
end

local function check(doc)
  check_closed()
  -- A fence that Pandoc cannot read stays in the text.
  doc:walk({
    Str = function(el)
      if el.text:match("^:::") then
        fail('a fence "' .. el.text .. '" was not read as one: check its braces and quotes, '
          .. "that every box is closed, and that a blank line precedes it")
      end
    end,
  })
  doc:walk({ Div = check_div })

  -- Hugo cannot keep a box inside an indented block.
  local function outside(block)
    block:walk({
      Div = function(div)
        local name = component(div)
        if name then
          fail("a " .. name .. " cannot sit inside a list or a quote")
        end
      end,
    })
  end
  doc:walk({ OrderedList = outside, BulletList = outside, DefinitionList = outside, BlockQuote = outside })

  -- result and formula belong to a walkthrough, as its own blocks.
  local inside, all = 0, 0
  doc:walk({
    Div = function(div)
      local name = component(div)
      if name == "result" or name == "formula" then
        all = all + 1
      end
      if name ~= "walkthrough" then
        return nil
      end
      local where = 'walkthrough "' .. div.attributes.title .. '"'
      local steps = false
      for _, block in ipairs(div.content) do
        steps = steps or block.t == "OrderedList"
        local part = block.t == "Div" and component(block)
        if part == "result" or part == "formula" then
          inside = inside + 1
        end
      end
      if not steps then
        fail(where .. " has no steps: write them as a numbered list")
      end
      div.content:walk({
        Div = function(inner)
          if component(inner) == "walkthrough" then
            fail(where .. " holds another walkthrough")
          end
        end,
      })
    end,
  })
  if all ~= inside then
    fail("result and formula go directly inside a walkthrough")
  end
end

-- Puts a marker before and after every chunk that echoes its code; Quarto
-- unwraps the chunks before hugo.lua sees them.
local function mark(blocks)
  local out = pandoc.Blocks({})
  for _, block in ipairs(blocks) do
    local echoes = false
    if block.t == "Div" and block.classes:includes("cell") then
      block:walk({
        CodeBlock = function(el)
          echoes = echoes or el.classes:includes("cell-code")
        end,
      })
    end
    if echoes then
      out:extend({ pandoc.RawBlock("lectures", "cell"), block, pandoc.RawBlock("lectures", "/cell") })
    else
      out:insert(block)
    end
  end
  return out
end

local function text(blocks)
  return pandoc.utils.stringify(blocks)
end

-- A table in a fig- chunk makes Quarto split the figure into parts numbered on
-- their own: the label that citations use is gone, and the render succeeds.
local function check_figure(cell)
  local parts, table_in = 0, nil
  cell:walk({
    Figure = function()
      parts = parts + 1
    end,
    Div = function(div)
      if div.identifier:match("^fig%-") then
        parts, table_in = parts + 1, div.identifier
      end
    end,
  })
  if table_in then
    -- Each part has a number after the label, unless there is only one.
    local label = parts > 1 and table_in:gsub("%-%d+$", "") or table_in
    fail("chunk " .. label .. ": a table in a fig- chunk breaks the figure's number and its "
      .. "citations; print the table in a chunk of its own")
  end
end

local function record(cell)
  local chunk = { code = "", output = "" }
  local name = cell.attributes.chunk
  local code, outputs = {}, {}
  cell:walk({
    CodeBlock = function(el)
      if el.classes:includes("cell-code") then
        -- A chunk that prints midway arrives in several pieces.
        code[#code + 1] = el.text
      else
        outputs[#outputs + 1] = el.text
      end
    end,
    Figure = function(el)
      name = el.identifier
      chunk.caption = text(el.caption.long)
      -- The page gets the caption as typed here, so a reference stays "@fig-x".
      el.caption.long:walk({
        Cite = function(cite)
          fail("chunk " .. name .. ": a figure caption cannot hold the reference "
            .. text(cite.content) .. "; say it in the text")
        end,
      })
      el:walk({
        Image = function(img)
          if chunk.figure then
            fail("chunk " .. name .. ": one figure per chunk, please")
          end
          chunk.figure = img.src
          chunk.alt = img.attributes["fig-alt"] or ""
        end,
      })
    end,
  })
  chunk.code = table.concat(code, "\n")
  chunk.output = table.concat(outputs, "\n")
  return name, chunk
end

function Pandoc(doc)
  check(doc)
  local chunks, any = {}, false
  doc:walk({
    Div = function(div)
      if not div.classes:includes("cell") then
        return nil
      end
      check_figure(div)
      local name, chunk = record(div)
      if not name or name == "" then
        return nil
      end
      if chunks[name] then
        fail("two chunks are named " .. name)
      end
      if chunk.figure and chunk.alt == "" then
        fail("chunk " .. name .. ": the figure needs fig-alt")
      end
      chunks[name], any = chunk, true
    end,
  })
  if any then
    local dir = pandoc.path.directory(quarto.doc.input_file)
    local file = assert(io.open(pandoc.path.join({ dir, "chunks.json" }), "w"))
    file:write(quarto.json.encode({ chunks = chunks }))
    file:close()
  end
  return doc:walk({ Blocks = mark })
end
