-- Before rendering: what depends on which pages there are. It writes, in _website/:
--
-- - sidebar.yml, the pages in the sidebar, the latest first;
-- - front.md, the first page: the latest entry, the month, the overviews and the calendar;
-- - pages.txt, the list of pages, for the calendar beside the entries.
--
-- The pages are those that `render` in _quarto.yml selects, so that a page left out there is left out everywhere.

local calendar = dofile("_website/calendar.lua")

-- What ends an entry, and is not a repository: `entries.open_heading` in colette.yml.
local open_heading = {{open}}

local function read(path)
  local file = io.open(path, "rb")
  if not file then return nil end
  local text = file:read("a"):gsub("\r\n", "\n")
  file:close()
  return text
end

local function write(path, text)
  local file = assert(io.open(path, "wb"))
  file:write(text)
  file:close()
end

-- When Quarto makes a single page, it says nothing of the others: what was written last still holds.
if not os.getenv("QUARTO_PROJECT_RENDER_ALL") and read("_website/pages.txt") then return end

local pages = {}
local function add_page(path) if path:match("^%d%d%d%d/index%.q?md$") or path:match("^%d%d%d%d/%d%d/[^/]+%.q?md$") then pages[path] = true end end
if os.getenv("QUARTO_PROJECT_RENDER_ALL") then
  for path in (os.getenv("QUARTO_PROJECT_INPUT_FILES") or ""):gmatch("[^\r\n]+") do add_page(path:gsub("\\", "/")) end
else
  for _, year in ipairs(pandoc.system.list_directory(".")) do
    if year:match("^%d%d%d%d$") then
      for _, name in ipairs(pandoc.system.list_directory(year)) do
        add_page(year .. "/" .. name)
        if name:match("^%d%d$") then
          for _, file in ipairs(pandoc.system.list_directory(year .. "/" .. name)) do add_page(year .. "/" .. name .. "/" .. file) end
        end
      end
    end
  end
end

-- ---- the periods ----

local function overview(folder)
  for _, name in ipairs({ "/index.md", "/index.qmd" }) do
    if pages[folder .. name] then return folder .. name end
  end
end

local function document(path)
  return pandoc.read(read(path), "commonmark_x+autolink_bare_uris")
end

-- The title of a page, and its blocks without it.
local function contents(path)
  local doc = document(path)
  local first = doc.blocks[1]
  if first and first.t == "Header" and first.level == 1 then
    doc.blocks:remove(1)
    return pandoc.utils.stringify(first), doc.blocks
  end
  return doc.meta.title and pandoc.utils.stringify(doc.meta.title), doc.blocks
end

-- Years, with their months, with their days: the latest first.
local years, folders = {}, {}
for path in pairs(pages) do
  local year, period = path:match("^(%d+)/(%w+)/[^/]+$")
  year = year or path:match("^(%d+)/index")
  if year and not folders[year] then
    folders[year] = { folder = year, periods = {} }
    years[#years + 1] = folders[year]
  end
  if period then
    local folder = year .. "/" .. period
    if not folders[folder] then
      folders[folder] = { folder = folder, month = period:match("^%d%d$") and year .. "-" .. period, days = {} }
      table.insert(folders[year].periods, folders[folder])
    end
    if path:match("/%d+%-%d+%-%d+%.q?md$") then table.insert(folders[folder].days, path) end
  end
end
local function latest_first(a, b) return a.folder > b.folder end
table.sort(years, latest_first)
local months, days = {}, {}
for _, year in ipairs(years) do
  table.sort(year.periods, latest_first)
  for _, period in ipairs(year.periods) do
    table.sort(period.days, function(a, b) return a > b end)
    if period.month then months[#months + 1] = period end
    for _, day in ipairs(period.days) do days[#days + 1] = day end
  end
end

-- ---- the sidebar ----

local lines = {}
local function add(depth, text) lines[#lines + 1] = string.rep("  ", depth) .. text end
local function add_section(depth, folder, name)
  local path = overview(folder)
  local title = path and contents(path) or name
  add(depth, '- section: "' .. title:gsub('[\\"]', "\\%0") .. '"')
  if path then add(depth + 1, "href: " .. path) end
end
add(0, "# Written by _website/pages.lua each time the website is made.")
add(0, "website:")
add(1, "sidebar:")
add(2, "contents:")
add(3, "- text: Home")
add(3, "  href: index.qmd")
for _, year in ipairs(years) do
  add_section(3, year.folder, year.folder)
  if #year.periods > 0 then add(4, "contents:") end
  for _, period in ipairs(year.periods) do
    add_section(5, period.folder, period.month and calendar.name(period.month) or period.folder)
    if #period.days > 0 then add(6, "contents:") end
    for _, day in ipairs(period.days) do add(7, "- " .. day) end
  end
end
write("_website/sidebar.yml", table.concat(lines, "\n") .. "\n")

-- ---- the first page ----

local function words(block)
  local _, count = pandoc.utils.stringify(block):gsub("%S+", "")
  return count
end

-- The first blocks of a page, whole, until there are enough words. Not its headings, graphs or status line.
local function opening(blocks, enough)
  local kept, count = pandoc.Blocks({}), 0
  for _, block in ipairs(blocks) do
    if block.t == "Header" and #kept > 0 then break end
    local prose = block.t == "Para" and not block.content[1].t:match("^Image$") or block.t:match("List$") or block.t == "BlockQuote"
    local status = block.t == "Para" and #block.content == 1 and block.content[1].t == "Emph"
    if prose and not status then
      if count >= enough then break end
      kept:insert(block)
      count = count + words(block)
    end
  end
  return kept
end

-- A link or an image of a page, from the top of the website.
local function from_top(blocks, folder)
  local function moved(target)
    if target:match("^%a[%w+.-]*:") or target:match("^[/#]") then return target end
    return pandoc.path.normalize(folder .. "/" .. target)
  end
  return blocks:walk({
    Link = function(link) link.target = moved(link.target); return link end,
    Image = function(image) image.src = moved(image.src); return image end
  })
end

local function markdown(blocks)
  return pandoc.write(pandoc.Pandoc(blocks), "markdown", { wrap_text = "none" })
end

local front = {}
local function put(...) for _, text in ipairs({ ... }) do front[#front + 1] = text end end

if #days > 0 then
  local path = days[1]
  local title, blocks = contents(path)
  local folder = path:match("^(.*)/")
  put("::: {.journal-front}", "::: {.journal-main}")

  put("::: {.journal-latest}", "[Latest entry]{.journal-label}", "## [" .. (title or path) .. "](" .. path .. ") {.unnumbered .unlisted}")
  put(markdown(from_top(opening(blocks, 60), folder)))
  local repositories = {}
  local section = 0
  for _, block in ipairs(blocks) do
    if block.t == "Header" and block.level == 2 then
      section = section + 1
      local name = pandoc.utils.stringify(block)
      -- The first section is the summary.
      if section > 1 and name ~= open_heading then repositories[#repositories + 1] = "[" .. name .. "](" .. path .. "#" .. block.identifier .. ")" end
    end
  end
  if #repositories > 0 then put("::: {.journal-repositories}", table.concat(repositories, " "), ":::") end
  put("[Read the day](" .. path .. "){.journal-more}", ":::")

  local month = months[1]
  local graph = month.folder .. "/activity.png"
  if read(graph) then
    local name = calendar.name(month.month)
    local target = overview(month.folder)
    local image = "![](" .. graph .. '){fig-alt="Repositories with journal entries in ' .. name .. '"}'
    put("## " .. name .. ", by repository", target and "[" .. image .. "](" .. target .. ")" or image)
  end

  local cards = {}
  for _, year in ipairs(years) do
    local periods = { { folder = year.folder } }
    for _, period in ipairs(year.periods) do periods[#periods + 1] = period end
    for _, period in ipairs(periods) do
      local page = overview(period.folder)
      if page then
        local name, text = contents(page)
        local about = opening(text, 1)
        cards[#cards + 1] = table.concat({
          "::: {.journal-card}", "### [" .. (name or period.folder) .. "](" .. page .. ") {.unnumbered .unlisted}",
          markdown(from_top(about, period.folder)), ":::"
        }, "\n\n")
      end
    end
  end
  if #cards > 0 then put("## The story so far", "::: {.journal-cards}", table.concat(cards, "\n\n"), ":::") end

  put(":::", "::: {.journal-calendars}")
  for _, period in ipairs(months) do put("```{=html}\n" .. calendar.html(period.month, pages, "", nil) .. "\n```") end
  put(":::", ":::")
  put("## Day by day")
else
  put("The first entry is still to come.")
end
write("_website/front.md", table.concat(front, "\n\n") .. "\n")

local list = {}
for path in pairs(pages) do list[#list + 1] = path end
table.sort(list)
write("_website/pages.txt", table.concat(list, "\n") .. "\n")
