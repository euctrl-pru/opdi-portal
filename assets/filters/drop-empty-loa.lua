--[[
Drop the "List of Acronyms" when it is empty.

The acronyms extension (rchaput/acronyms) always appends the heading of the
list, also on a page that uses no acronym (`include_unused: false` leaves the
list itself empty). This filter runs after it and removes that heading and the
empty list, so the page and its table of contents show no empty section.
--]]

local LOA_ID = "acronyms_HEADER_LOA"

function Pandoc(doc)
  local blocks = doc.blocks
  for i = #blocks, 1, -1 do
    local b = blocks[i]
    if b.t == "Header" and b.identifier == LOA_ID then
      local nxt = blocks[i + 1]
      local empty = nxt == nil
        or (nxt.t == "DefinitionList" and #nxt.content == 0)
      if empty then
        if nxt ~= nil then blocks:remove(i + 1) end
        blocks:remove(i)
      end
    end
  end
  return doc
end
