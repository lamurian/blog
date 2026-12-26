-- Runs first. Records every named chunk in chunks.json, beside the chapter, so
-- that slides.yaml can show its code, output or figure without copying it.
-- A chunk's name is its figure label (fig-...) or its "chunk" option.

local function text(blocks)
  return pandoc.utils.stringify(blocks)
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
      el:walk({
        Image = function(img)
          if chunk.figure then
            error("chunk " .. name .. ": one figure per chunk, please")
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
  local chunks, any = {}, false
  doc:walk({
    Div = function(div)
      if not div.classes:includes("cell") then
        return nil
      end
      local name, chunk = record(div)
      if not name or name == "" then
        return nil
      end
      if chunks[name] then
        error("two chunks are named " .. name)
      end
      if chunk.figure and chunk.alt == "" then
        error("chunk " .. name .. ": the figure needs fig-alt")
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
end
