-- Nest the included NEWS headings beneath the homepage release announcement.
function Div(notes)
  if notes.classes:includes("bear-release-content") then
    return notes:walk({
      Header = function(heading)
        heading.level = math.min(heading.level + 2, 6)
        return heading
      end
    })
  end
end
