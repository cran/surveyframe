-- report-tables.lua
-- A table too wide for a portrait page goes in a landscape section of its
-- own. report.qmd marks it with a Div of class "sf-landscape", from the
-- widths it measures; this filter turns that Div into the format's own
-- section change. HTML keeps the Div, since a web page has no orientation.
--
-- Word: a paragraph whose section properties end the portrait section
-- before the table, and 1 ending the landscape section after it. The page
-- size is A4 with 1-inch margins, as apa-reference.docx states.
-- OpenDocument: empty paragraphs in the SF_Landscape and SF_Portrait styles
-- of apa-reference.odt, which switch the master page.
-- Typst and LaTeX: a flipped page, and pdflscape's landscape environment.

local margins = '<w:pgMar w:top="1440" w:right="1440" w:bottom="1440" w:left="1440" '
  .. 'w:header="720" w:footer="720" w:gutter="0"/>'
local portrait = '<w:pgSz w:w="11906" w:h="16838"/>' .. margins
local landscape = '<w:pgSz w:w="16838" w:h="11906" w:orient="landscape"/>' .. margins

local function section(props)
  return pandoc.RawBlock('openxml', '<w:p><w:pPr><w:sectPr>' .. props .. '</w:sectPr></w:pPr></w:p>')
end

local function around(before, content, after)
  local out = { before }
  for _, block in ipairs(content) do table.insert(out, block) end
  table.insert(out, after)
  return out
end

function Div(el)
  if not el.classes:includes('sf-landscape') then return nil end
  if FORMAT:match('docx') then
    return around(section(portrait), el.content, section(landscape))
  elseif FORMAT:match('odt') or FORMAT:match('opendocument') then
    return around(pandoc.RawBlock('opendocument', '<text:p text:style-name="SF_Landscape"/>'),
                  el.content,
                  pandoc.RawBlock('opendocument', '<text:p text:style-name="SF_Portrait"/>'))
  elseif FORMAT:match('typst') then
    return around(pandoc.RawBlock('typst', '#set page(flipped: true)'), el.content,
                  pandoc.RawBlock('typst', '#set page(flipped: false)'))
  elseif FORMAT:match('latex') then
    return around(pandoc.RawBlock('latex', '\\begin{landscape}'), el.content,
                  pandoc.RawBlock('latex', '\\end{landscape}'))
  end
  return nil
end

-- The rules between report sections belong to the web page. An APA paper
-- has none, and in Word LibreOffice drew pandoc's rule as a stray tick.
function HorizontalRule(el)
  if FORMAT:match('html') then return nil end
  return {}
end

-- A Typst table as Word's: as wide as its content, with a rule above the
-- table and at its foot as well as pandoc's rule under the header. pandoc
-- gave a table with a long markdown row relative widths, which stretched it
-- across the page, and drew no rule above it or at its foot. The table is
-- written by pandoc's own Typst writer and the 2 rules added to its text. A
-- pandoc too old to write a Typst table header leaves the table as it was.
function Table(tbl)
  if not FORMAT:match('typst') then return nil end
  for i, spec in ipairs(tbl.colspecs) do
    tbl.colspecs[i] = { spec[1], pandoc.ColWidthDefault }
  end
  local s = pandoc.write(pandoc.Pandoc({ tbl }), 'typst')
  local head = s:find('table.header(', 1, true)
  local last, from = nil, 1
  while true do
    local a, b = s:find('\n%s*%)%]', from)
    if not a then break end
    last, from = a, b + 1
  end
  local start = s:find('#table(', 1, true)
  if not head or not last or not start or last < head or start > head then return tbl end
  -- The table alone, centred, without pandoc's figure around it: a Typst
  -- figure does not break, so a long table's last rows were printed over
  -- each other at the foot of the page.
  s = '#align(center)[' .. s:sub(start, head - 1) .. 'table.hline(stroke: 1pt),\n    ' .. s:sub(head, last)
    .. '    table.hline(stroke: 1pt),\n)]\n'
  return pandoc.RawBlock('typst', s)
end

-- A heading just before a landscape table goes into its landscape section,
-- so it is not left alone at the foot of the portrait page before it, as
-- the Codebook heading was in Word and ODT. The short paragraphs between
-- the heading and the table, such as a research question's result line, go
-- with it, where they were left alone on a page of their own (first_survey's
-- RQ 2 in PDF). The web page keeps them outside.
local function heading_into_landscape(blocks)
  if FORMAT:match('html') then return nil end
  local short = { Para = true, Plain = true, BlockQuote = true, LineBlock = true }
  local out = {}
  for _, b in ipairs(blocks) do
    if b.t == 'Div' and b.classes:includes('sf-landscape') then
      -- Look back over at most 4 short blocks for the heading they sit under.
      local k, found = #out, nil
      while k >= 1 and #out - k < 5 do
        local p = out[k]
        if p.t == 'Header' then found = k break end
        if not short[p.t] then break end
        k = k - 1
      end
      if found then
        for j = #out, found, -1 do
          b.content:insert(1, out[j])
          table.remove(out, j)
        end
      end
    end
    table.insert(out, b)
  end
  return out
end

-- A Typst heading in a sticky block of its own, so it stays on the page of
-- what follows it. Quarto put each heading in a block that does not stick,
-- so a heading could end a page with its first table on the next.
local function Header(el)
  if not FORMAT:match('typst') then return nil end
  local text = pandoc.write(pandoc.Pandoc({ pandoc.Plain(el.content) }), 'typst'):gsub('%s+$', '')
  local args = 'level: ' .. el.level
  if el.classes:includes('unnumbered') then args = args .. ', numbering: none' end
  local label = el.identifier ~= '' and (' <' .. el.identifier .. '>') or ''
  return pandoc.RawBlock('typst', '#block(sticky: true)[#heading(' .. args .. ')[' .. text .. ']' .. label .. ']')
end

-- A label such as "R code:" stays on the page of the code under it: in
-- Typst a sticky block, in LaTeX no page break after it. Typst left
-- first_survey's "R code:" at the foot of a page.
local function label_with_code(blocks)
  local typst, latex = FORMAT:match('typst'), FORMAT:match('latex')
  if not typst and not latex then return nil end
  local out = {}
  for i, b in ipairs(blocks) do
    local nxt = blocks[i + 1]
    local text = (b.t == 'Para' or b.t == 'Plain') and pandoc.utils.stringify(b) or ''
    if nxt and nxt.t == 'CodeBlock' and #text <= 60 and text:match(':$') then
      if typst then
        local body = pandoc.write(pandoc.Pandoc({ pandoc.Plain(b.content) }), 'typst'):gsub('%s+$', '')
        table.insert(out, pandoc.RawBlock('typst', '#block(sticky: true)[' .. body .. ']'))
      else
        table.insert(out, b)
        table.insert(out, pandoc.RawBlock('latex', '\\nopagebreak[4]'))
      end
    else
      table.insert(out, b)
    end
  end
  return out
end

-- In LaTeX the space test before a table (\\sfneedspace in report.qmd) goes
-- before a heading just above it, with room for the heading too. After the
-- heading, its page break left first_survey's "Data Quality" at the foot of
-- a page.
local function space_before_heading(blocks)
  if not FORMAT:match('latex') then return nil end
  local out, i = {}, 1
  while i <= #blocks do
    local b, nxt = blocks[i], blocks[i + 1]
    local n = nxt and nxt.t == 'RawBlock' and nxt.format == 'latex'
      and nxt.text:match('^%s*\\sfneedspace{(%d+)\\baselineskip}%s*$')
    if b.t == 'Header' and n then
      table.insert(out, pandoc.RawBlock('latex', '\\sfneedspace{' .. (tonumber(n) + 3) .. '\\baselineskip}'))
      table.insert(out, b)
      i = i + 2
    else
      table.insert(out, b)
      i = i + 1
    end
  end
  return out
end

-- The heading moves before the Div is turned into its section change.
return {
  { Blocks = function(blocks)
      local moved = heading_into_landscape(blocks) or blocks
      moved = label_with_code(moved) or moved
      return space_before_heading(moved) or moved
    end },
  { Div = Div, Header = Header, HorizontalRule = HorizontalRule, Table = Table }
}
