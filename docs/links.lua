-- Links from these pages to files elsewhere in the repository (../examples/,
-- ../schemas/ and so on) point to GitHub, where they can be read.
local repo = "https://github.com/ArmandoFalcucci/RStoneCollector/"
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
