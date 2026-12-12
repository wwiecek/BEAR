-- Show the v3 section of NEWS with its subsections under the announcement.
function Div(notes)
  if not notes.classes:includes("bear-release-content") then
    return
  end

  local content = pandoc.List()
  local in_release = false
  for _, block in ipairs(notes.content) do
    if block.t == "Header" and block.level == 1 then
      if in_release then break end
      in_release = pandoc.utils.stringify(block.content):match("^BEAR v3%s") ~= nil
    elseif in_release then
      if block.t == "Header" then
        block.level = math.min(block.level + 1, 6)
      end
      content:insert(block)
    end
  end
  notes.content = content
  return notes
end
