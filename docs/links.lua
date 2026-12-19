-- Links from these pages to files elsewhere in the repository (../examples/,
-- ../schemas/ and so on) point to GitHub, where they can be read.
local repo = "https://github.com/ArmandoFalcucci/RStone/"
function Link(el)
  local t = el.target
  if t:match("^%.%./") then
    local path = t:gsub("^%.%./", "")
    local kind = (path:match("/$") or not path:match("%.[%w]+$")) and "tree/main/" or "blob/main/"
    el.target = repo .. kind .. path
  end
  return el
end

-- The guides take their title from their first heading; use it for the
-- browser tab too, instead of the file name.
function Pandoc(doc)
  if not doc.meta.title and doc.blocks[1] and doc.blocks[1].t == "Header" then
    doc.meta.pagetitle = pandoc.utils.stringify(doc.blocks[1])
  end
  return doc
end

-- A screenshot with a dark version beside it (images/<name>-dark.png next to
-- images/<name>.png) carries the dark file's path; theme-images.html shows it
-- whenever the page is in dark mode.
local function exists(path)
  local f = io.open(path, "r")
  if f then f:close() return true end
  return false
end
function Image(el)
  local dark = el.src:gsub("%.png$", "-dark.png")
  if dark == el.src then return el end
  local input = (quarto and quarto.doc and quarto.doc.input_file) or PANDOC_STATE.input_files[1] or "."
  if exists(pandoc.path.join({pandoc.path.directory(input), dark})) then
    el.attributes["data-dark-src"] = dark
  end
  return el
end
