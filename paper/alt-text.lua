-- Gives each figure, in order, the description written by tutorial.qmd.
local lines, k = {}, 0
for l in io.lines("alt-text.txt") do lines[#lines + 1] = l end
function Image(img)
  k = k + 1
  assert(lines[k], "a figure has no description")
  img.caption = pandoc.Inlines(pandoc.Str(lines[k]))
  img.attributes["fig-alt"] = lines[k]
  img.attributes["alt"] = lines[k]
  if k > 3 then img.attributes.width, img.attributes.height = "2.6in", nil end -- two side by side
  return img
end
