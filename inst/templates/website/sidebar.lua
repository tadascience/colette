-- Before rendering: list the pages in _website/sidebar.yml, the latest first. Quarto can list them by itself, but in
-- the order of their names and with the months that have no entry apart.

local function names_in(directory)
  local names = pandoc.system.list_directory(directory)
  table.sort(names, function(a, b) return a > b end)
  return names
end

-- The overview of a period, when there is one, and its title.
local function overview(directory)
  for _, name in ipairs({ "index.md", "index.qmd" }) do
    local path = directory .. "/" .. name
    local file = io.open(path, "rb")
    if file then
      local text = "\n" .. file:read("a")
      file:close()
      return path, text:match("\n#%s+([^\r\n]+)") or text:match("\ntitle:%s*[\"']?([^\r\n\"']+)")
    end
  end
end

local lines = {}
local function add(depth, text) lines[#lines + 1] = string.rep("  ", depth) .. text end
local function quoted(text) return '"' .. text:gsub('[\\"]', "\\%0") .. '"' end

-- A period with its pages below it.
local function add_section(depth, directory, name)
  local path, title = overview(directory)
  add(depth, "- section: " .. quoted(title or name))
  if path then add(depth + 1, "href: " .. path) end
end

add(0, "# Written by _website/sidebar.lua each time the website is made.")
add(0, "website:")
add(1, "sidebar:")
add(2, "contents:")
add(3, "- text: Latest entries")
add(3, "  href: index.qmd")
for _, year in ipairs(names_in(".")) do
  if year:match("^%d%d%d%d$") then
    local periods = {}
    for _, name in ipairs(names_in(year)) do
      local directory = year .. "/" .. name
      if name:match("^%d%d$") or name:match("^Q[1-4]$") then
        local days = {}
        for _, file in ipairs(names_in(directory)) do
          if file:match("^%d%d%d%d%-%d%d%-%d%d%.q?md$") then days[#days + 1] = directory .. "/" .. file end
        end
        if #days > 0 or overview(directory) then
          periods[#periods + 1] = { directory = directory, name = year .. "-" .. name, days = days }
        end
      end
    end
    if #periods > 0 or overview(year) then add_section(3, year, year) end
    if #periods > 0 then add(4, "contents:") end
    for _, period in ipairs(periods) do
      add_section(5, period.directory, period.name)
      if #period.days > 0 then add(6, "contents:") end
      for _, day in ipairs(period.days) do add(7, "- " .. day) end
    end
  end
end

local file = assert(io.open("_website/sidebar.yml", "wb"))
file:write(table.concat(lines, "\n"), "\n")
file:close()
