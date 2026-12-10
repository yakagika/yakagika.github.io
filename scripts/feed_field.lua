-- Run after citeproc. Python supplies the site index and reads the conversion report.
local context_file = assert(io.open(os.getenv("FEED_FIELD_CONTEXT"), "r"))
local context = pandoc.json.decode(context_file:read("*a"))
context_file:close()

local report = { warnings = {}, errors = {}, headings = {}, tables = {} }
local notes = pandoc.List()
local markdown = "commonmark+pipe_tables+tex_math_dollars+strikeout+raw_html"

local function issue(kind, message)
  table.insert(report[kind], message)
end

local function block_url(target)
  local name, anchor = target:match("^([^#]+)#?(.*)$")
  local block = name and context.blocks[name]
  if not block then
    issue("errors", "不明なブロック: " .. target)
  elseif not block.published then
    issue("warnings", "未公開のブロック: " .. target)
  elseif anchor == "" then
    return block.url
  elseif block.anchors[anchor] then
    return block.anchors[anchor]
  else
    issue("warnings", "節が見つからないため入口へリンク: " .. target)
    return block.url
  end
end

local function link(el)
  local url = el.target
  if url:sub(1, 6) == "block:" then
    el.target = block_url(url:sub(7)) or ""
  elseif url:sub(1, 1) == "#" then
    el.target = block_url(context.block .. url) or ""
  elseif url:sub(1, 1) == "/" then
    el.target = context.site .. url
  elseif not url:match("^https?://") then
    issue("errors", "未対応のリンク: " .. url)
    el.target = ""
  end
  if el.target == "" then
    return el.content
  end
  el.attr = pandoc.Attr()
  return el
end

local function image(el)
  if el.src:match("^/images/") then
    el.src = el.src:sub(2)
    table.insert(report.images, el.src)
  else
    issue("errors", "未対応の画像のパス: " .. el.src)
  end
  el.attr = pandoc.Attr()
  return el
end

local function raw(el, value)
  return el and (el.tag == "RawBlock" or el.tag == "RawInline")
    and el.format == "html" and el.text == value
end

local function inlines(items)
  local result = pandoc.List()
  local i = 1
  while i <= #items do
    local el = items[i]
    if raw(el, "<code>") then
      local stop = i + 1
      while items[stop] and items[stop].tag ~= "RawInline" do
        stop = stop + 1
      end
      if raw(items[stop], "</code>") then
        local content = pandoc.List()
        for j = i + 1, stop - 1 do
          content:insert(items[j])
        end
        result:insert(pandoc.Code(pandoc.utils.stringify(content)))
        i = stop
      else
        issue("errors", "対応する </code> がありません")
      end
    elseif el.tag == "RawInline" then
      issue("errors", "未対応の RawInline: " .. el.text)
    else
      result:insert(el)
    end
    i = i + 1
  end
  return result
end

local function details_summary(items, i)
  local el = items[i]
  if raw(el, "<summary>") and items[i + 1] and raw(items[i + 2], "</summary>") then
    local content = items[i + 1]
    if content.tag == "Plain" or content.tag == "Para" then
      local rendered = pandoc.write(pandoc.Pandoc({content}), markdown, {wrap_text = "none"})
      return rendered:gsub("%s+$", ""):gsub("\n", " "), i + 2
    end
  end
  if el and el.tag == "RawBlock" and el.format == "html" then
    return el.text:match("^<summary>([^\n]*)</summary>$"), i
  end
end

local function blocks(items)
  local result = pandoc.List()
  local i = 1
  while i <= #items do
    local el = items[i]
    if el.tag == "RawBlock" then
      if el.format == "html" and
          (el.text == "<details>" or el.text:match("^<details%s+[^<>]+>$")) then
        local summary, stop = details_summary(items, i + 1)
        if summary then
          result:insert(pandoc.RawBlock("html", "<details><summary>" .. summary .. "</summary>"))
          i = stop
        else
          issue("errors", "details に対応する summary がありません")
        end
      elseif raw(el, "</details>") then
        result:insert(el)
      else
        issue("errors", "未対応の RawBlock: " .. el.text)
      end
    elseif el.tag == "CodeBlock" and #el.classes == 0 then
      -- CommonMark otherwise writes indented code. Keep explicit boundaries in lists too.
      local width = 3
      for run in el.text:gmatch("~+") do
        width = math.max(width, #run + 1)
      end
      local fence = string.rep("~", width)
      result:insert(pandoc.RawBlock("markdown", fence .. "\n" .. el.text .. "\n" .. fence))
    else
      result:insert(el)
    end
    i = i + 1
  end
  return result
end

local function figure(el)
  local result = el.content
  for i, block in ipairs(el.caption.long) do
    if i == 1 then
      if block.tag == "Plain" or block.tag == "Para" then
        block = pandoc.Para(pandoc.List({pandoc.Str("図:"), pandoc.Space()}) .. block.content)
      else
        result:insert(pandoc.Para({pandoc.Str("図:")}))
      end
    end
    result:insert(block)
  end
  return result
end

local function japanese(text)
  for _, c in utf8.codes(text) do
    if (c >= 0x3040 and c <= 0x30ff) or (c >= 0x3400 and c <= 0x9fff)
        or (c >= 0xff00 and c <= 0xffef) then
      return true
    end
  end
  return false
end

local function div(el)
  if el.identifier == "refs" then
    el = el:walk({Emph = function(emph)
      if japanese(pandoc.utils.stringify(emph)) then
        return pandoc.List({pandoc.Str("『")}) .. emph.content .. {pandoc.Str("』")}
      end
    end})
  end
  local label
  if el.classes:includes("note") then
    label = "補足"
  elseif el.classes:includes("warn") then
    label = "注意"
  else
    return el.content
  end
  -- A box that already opens with a bold title such as "**補足. 題**"
  -- keeps that title instead of gaining a second label above it.
  local first = el.content[1]
  if first and first.tag == "Para" and first.content[1] and first.content[1].tag == "Strong" then
    local text = pandoc.utils.stringify(first.content[1])
    if text:sub(1, #label) == label then
      return pandoc.BlockQuote(el.content)
    end
  end
  local title = pandoc.List({pandoc.Str(label)})
  if el.content[1] and el.content[1].tag == "Header" then
    title:insert(pandoc.Str(":"))
    title:insert(pandoc.Space())
    title:extend(el.content:remove(1).content)
  end
  el.content:insert(1, pandoc.Para({pandoc.Strong(title)}))
  return pandoc.BlockQuote(el.content)
end

local function split_display(el)
  local parts, paragraph = pandoc.List(), pandoc.List()
  local function flush()
    while paragraph[#paragraph] and
        (paragraph[#paragraph].tag == "Space" or paragraph[#paragraph].tag == "SoftBreak") do
      paragraph:remove()
    end
    if #paragraph > 0 then
      parts:insert(pandoc.Para(paragraph))
    end
    paragraph = pandoc.List()
  end
  for _, inline in ipairs(el.content) do
    if inline.tag == "Math" and inline.mathtype == "DisplayMath" then
      flush()
      parts:insert(pandoc.Para({inline}))
    elseif #paragraph > 0 or (inline.tag ~= "Space" and inline.tag ~= "SoftBreak") then
      paragraph:insert(inline)
    end
  end
  if #parts == 0 then
    return nil
  end
  flush()
  return parts
end

local function add_notes(doc)
  if #notes == 0 then
    return
  end
  local position = #doc.blocks + 1
  for i, el in ipairs(doc.blocks) do
    if el.tag == "Div" and el.identifier == "refs" then
      position = i
      if i > 1 and doc.blocks[i - 1].tag == "Header"
          and pandoc.utils.stringify(doc.blocks[i - 1]) == "参考文献" then
        position = i - 1
      end
      break
    end
  end
  doc.blocks:insert(position, pandoc.Header(1, "注"))
  doc.blocks:insert(position + 1, pandoc.OrderedList(notes))
end

local function prerequisite_paragraph()
  local items = pandoc.List({pandoc.Str("前提のブロック:"), pandoc.Space()})
  for i, name in ipairs(context.requires) do
    if i > 1 then
      items:extend({pandoc.Str(","), pandoc.Space()})
    end
    local block = context.blocks[name]
    local title = block and block.title or name
    local url = block_url(name)
    items:insert(url and pandoc.Link(title, url) or pandoc.Str(title))
  end
  return pandoc.Para(items)
end

function Pandoc(doc)
  report.images = {}
  doc = doc:walk({Note = function(note)
    notes:insert(note.content)
    -- A source link label must not become a footnote marker in the feed.
    return pandoc.Str("[注 " .. #notes .. "]")
  end})
  add_notes(doc)
  doc = doc:walk({Inlines = inlines, Blocks = blocks})
  doc = doc:walk({
    Cite = function(el)
      if not context.citeproc then
        issue("errors", "文献表を指定していない引用: " .. pandoc.utils.stringify(el))
      end
      return el.content
    end,
    Link = link,
    Image = image,
    Span = function(el) return el.content end,
    Figure = figure,
    Div = div,
  })
  doc = doc:walk({Para = split_display, Plain = split_display})
  doc = doc:walk({Table = function(el)
    table.insert(report.tables, #el.colspecs)
    -- CommonMark's writer leaves pipes inside code and TeX untouched.
    -- markdown-it removes one backslash before parsing each pipe-table cell.
    local function escape_pipe(inline)
      inline.text = inline.text:gsub("|", "\\|")
      return inline
    end
    return el:walk({Code = escape_pipe, Math = escape_pipe})
  end})
  for _, el in ipairs(doc.blocks) do
    if el.tag == "Header" and el.level == 1 then
      local title = pandoc.utils.stringify(el)
      if title ~= "演習" and title ~= "参考文献" and title ~= "注" then
        table.insert(report.headings, title)
      end
    end
  end
  if #context.requires > 0 then
    doc.blocks:insert(1, prerequisite_paragraph())
  end
  doc.meta = {}
  local output = assert(io.open(os.getenv("FEED_FIELD_REPORT"), "w"))
  output:write(pandoc.json.encode(report))
  output:close()
  return doc
end
