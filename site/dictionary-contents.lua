-- Link to the groups in a dataset dictionary, counting one column per body row.
function Div(dictionary)
  if not dictionary.classes:includes("dataset-dictionary") then
    return
  end

  local groups = {}
  local group
  local first_heading
  for index, block in ipairs(dictionary.content) do
    if block.t == "Header" and block.level == 3 then
      first_heading = first_heading or index
      group = { heading = block, columns = 0 }
      table.insert(groups, group)
    elseif block.t == "Table" and group then
      for _, body in ipairs(block.bodies) do
        group.columns = group.columns + #body.body
      end
      dictionary.content[index] = pandoc.Div({ block },
        pandoc.Attr("", { "dataset-dictionary-table", "column-body-outset-right" }))
    end
  end

  local links = {}
  for _, section in ipairs(groups) do
    if section.columns > 0 then
      local label = pandoc.utils.stringify(section.heading.content)
      label = string.format("%s (%d)", label, section.columns)
      local link = pandoc.Link(label, "#" .. section.heading.identifier)
      table.insert(links, { pandoc.Plain({ link }) })
    end
  end
  if #links > 0 then
    local attributes = pandoc.Attr("", { "dictionary-contents" },
      { role = "navigation", ["aria-label"] = "Data dictionary contents" })
    dictionary.content:insert(first_heading,
      pandoc.Div({ pandoc.BulletList(links) }, attributes))
    return dictionary
  end
end
