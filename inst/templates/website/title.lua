-- A page of the journal starts with its title as a heading, and has no front matter. Quarto wants a title in the
-- metadata, for the browser's tab, the search and the feed: give it that heading.
function Pandoc(doc)
  local first = doc.blocks[1]
  if doc.meta.title or not first or first.t ~= "Header" or first.level ~= 1 then return nil end
  doc.meta.title = pandoc.MetaInlines(first.content)
  doc.meta.pagetitle = pandoc.utils.stringify(first.content)
  doc.blocks:remove(1)
  return doc
end
