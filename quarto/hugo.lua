-- Runs last. Fits Quarto's Markdown to this site: inline math in \( \), the
-- only inline delimiter hugo.toml accepts, links from the site root as written
-- (Quarto makes them relative to the file), figures with a visible caption and
-- their own alt text (Quarto puts the caption in the alt attribute), and square
-- brackets in text (Pandoc writes \[, which hugo.toml reads as display math).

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
