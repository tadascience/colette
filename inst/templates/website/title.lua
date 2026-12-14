-- A page of the journal starts with its title as a heading, and has no front matter. Quarto wants a title in the
-- metadata, for the browser's tab, the search and the feed: give it that heading.
--
-- A day also gets its graph, when there is one, after its summary.
--
-- The pages of a month and its days also get its calendar, and the first page gets what pages.lua wrote for it.

local function add_calendar(doc)
  local root = quarto.project.directory
  if not root then return end
  local here = pandoc.path.make_relative(quarto.doc.input_file, root):gsub("\\", "/")
  local year, month = here:match("^(%d%d%d%d)/(%d%d)/[^/]+$")
  local file = month and io.open(root .. "/_website/pages.txt", "rb")
  if not file then return end
  local pages = {}
  for path in file:read("a"):gmatch("[^\r\n]+") do pages[path] = true end
  file:close()
  local calendar = dofile(root .. "/_website/calendar.lua")
  local html = calendar.html(year .. "-" .. month, pages, "../../", here)
  -- Beside the text when there is room, above the table of contents; below the text otherwise.
  doc.blocks:insert(pandoc.RawBlock("html", '<nav id="journal-calendar" aria-label="Calendar">' .. html .. [[</nav>
<script>
(() => {
  const calendar = document.getElementById("journal-calendar");
  const margin = document.getElementById("quarto-margin-sidebar");
  const home = calendar.parentNode, after = calendar.nextSibling;
  const place = () => margin && getComputedStyle(margin).display !== "none"
    ? margin.prepend(calendar) : home.insertBefore(calendar, after);
  addEventListener("DOMContentLoaded", place);
  addEventListener("resize", place);
})();
</script>]]))
end

-- The graph of a day is beside its page: 2026-12-11.png for 2026-12-11.md, when `graphs.days` is true in colette.yml.
-- It is added here, so that entries are only their text.
local function add_graph(doc)
  local year, month, day = quarto.doc.input_file:gsub("\\", "/"):match("/(%d%d%d%d)%-(%d%d)%-(%d%d)%.q?md$")
  if not year then return end
  local name = year .. "-" .. month .. "-" .. day
  local file = io.open(pandoc.path.join({ pandoc.path.directory(quarto.doc.input_file), name .. ".png" }), "rb")
  if not file then return end
  file:close()
  local alt = "GitHub activity on " .. name .. ", with a row per repository, and a dot per half hour with commits, issues or pull requests."
  local image = pandoc.Image({}, name .. ".png", "", { ["fig-alt"] = alt })
  local at, sections = #doc.blocks + 1, 0
  for i, block in ipairs(doc.blocks) do
    if block.t == "Header" and block.level == 2 then
      sections = sections + 1
      if sections == 2 then at = i break end
    end
  end
  doc.blocks:insert(at, pandoc.Para({ image }))
end

function Pandoc(doc)
  local first = doc.blocks[1]
  if not doc.meta.title and first and first.t == "Header" and first.level == 1 then
    doc.meta.title = pandoc.MetaInlines(first.content)
    doc.meta.pagetitle = pandoc.utils.stringify(first.content)
    doc.blocks:remove(1)
  end
  add_graph(doc)
  add_calendar(doc)
  return doc:walk({
    Div = function(div)
      if div.identifier ~= "journal-front" then return nil end
      local file = assert(io.open(quarto.project.directory .. "/_website/front.md", "rb"))
      div.content = pandoc.read(file:read("a"), "markdown").blocks
      file:close()
      return div
    end
  })
end
