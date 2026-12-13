-- The calendar of a month, as HTML: a link for each day with an entry. Used for the first page and beside the entries.
local calendar = {}

local names = { "January", "February", "March", "April", "May", "June", "July", "August", "September",
  "October", "November", "December" }

function calendar.name(month)
  local year, number = month:match("^(%d+)-(%d+)$")
  return names[tonumber(number)] .. " " .. year
end

-- `pages` has the paths of the website's pages; `up` leads from the page to the top of the website; `here` is the page's path.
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
  local out = { '<table class="journal-calendar"><caption>' .. (overview and link(overview, title) or title) .. "</caption><thead><tr>" }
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
