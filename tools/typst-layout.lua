local function pagebreak()
  return pandoc.RawBlock("typst", "#pagebreak()")
end

-- function Header(el)
--   if el.level == 1 then
--     return {
--       pagebreak(),
--       el
--     }
--   end
-- end

function HorizontalRule()
  return pagebreak()
end
