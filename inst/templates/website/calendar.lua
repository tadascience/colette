-- The calendar of a month, as HTML: a link for each day with an entry. Used for the first page and beside the entries.
local calendar = {}

local names = { "January", "February", "March", "April", "May", "June", "July", "August", "September",
  "October", "November", "December" }

function calendar.name(month)
  local year, number = month:match("^(%d+)-(%d+)$")
  return names[tonumber(number)] .. " " .. year
end

-- The page of the nearest month before (`step` -1) or after (1) that has any: its overview, or else its latest entry.
local function nearest(month, pages, step)
  local found, target
  for path in pairs(pages) do
    local year, number, name = path:match("^(%d+)/(%d%d)/(.+)%.q?md$")
    local other = year and year .. "-" .. number
    if other and (step < 0 and other < month or step > 0 and other > month) then
      local closer = not found or (step < 0 and other > found or step > 0 and other < found)
      -- "index" sorts after the days.
      if closer or other == found and name > target.name then found, target = other, { path = path, name = name } end
    end
  end
  return found, target and target.path
end

-- `pages` has the paths of the website's pages; `up` leads from the page to the top of the website; `here` is the page's
-- path. Beside a page, the calendar leads to the months before and after. The first page shows them all.
function calendar.html(month, pages, up, here)
  local year, number = month:match("^(%d+)-(%d+)$")
  local folder = year .. "/" .. number .. "/"
  local function link(path, text, label)
    local current = path == here and ' aria-current="page"' or ""
    return string.format('<a href="%s%s"%s%s>%s</a>', up, path:gsub("%.q?md$", ".html"),
      label and ' aria-label="' .. label .. '"' or "", current, text)
  end
  local function find(stem)
    for _, extension in ipairs({ ".md", ".qmd" }) do
      if pages[folder .. stem .. extension] then return folder .. stem .. extension end
    end
  end

  local overview = find("index")
  local title = calendar.name(month)
  local caption = overview and link(overview, title) or title
  if here then
    local function arrow(step, sign, which)
      local other, path = nearest(month, pages, step)
      return other and link(path, sign, which .. " month: " .. calendar.name(other)) or '<span aria-hidden="true">' .. sign .. "</span>"
    end
    caption = '<span class="journal-month"><span>' .. caption .. '</span><span class="journal-arrows">' ..
      arrow(-1, "‹", "Previous") .. arrow(1, "›", "Next") .. "</span></span>"
  end
  local out = { '<table class="journal-calendar"><caption>' .. caption .. "</caption><thead><tr>" }
  for _, day in ipairs({ "Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday" }) do
    out[#out + 1] = string.format('<th scope="col" abbr="%s">%s</th>', day, day:sub(1, 1))
  end
  out[#out + 1] = "</tr></thead><tbody><tr>"
  local first = os.date("*t", os.time({ year = year, month = number, day = 1, hour = 12 })).wday
  -- The day before the first of the next month.
  local last = os.date("*t", os.time({ year = year, month = tonumber(number) + 1, day = 0, hour = 12 })).day
  -- Weeks start on Monday.
  local column = (first + 5) % 7
  out[#out + 1] = string.rep("<td></td>", column)
  for day = 1, last do
    if column == 7 then
      out[#out + 1] = "</tr><tr>"
      column = 0
    end
    local path = find(string.format("%s-%s-%02d", year, number, day))
    out[#out + 1] = "<td>" .. (path and link(path, day, day .. " " .. title) or day) .. "</td>"
    column = column + 1
  end
  out[#out + 1] = string.rep("<td></td>", 7 - column) .. "</tr></tbody></table>"
  return table.concat(out)
end

return calendar
