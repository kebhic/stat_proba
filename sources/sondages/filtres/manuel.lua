-- Typographie française, cadres du manuel et blocs de code « entrée / sortie ».
local NB = "\u{00A0}"
local avant = { [":"]=NB, [";"]=NB, ["!"]=NB, ["?"]=NB, ["»"]=NB, ["%"]=NB }
local function Inlines(l)
  for i = 2, #l - 1 do
    if l[i].t == "Space" or l[i].t == "SoftBreak" then
      local a, b = l[i-1], l[i+1]
      if b.t == "Str" and b.text ~= "" then
        local c = utf8.char(utf8.codepoint(b.text, 1))
        if avant[c] and not b.text:match("^::") then l[i] = pandoc.Str(avant[c]) end
      end
      if a.t == "Str" and b.t == "Str" and a.text:match("%d$") and b.text:match("^%d%d%d%f[%D]") then l[i] = pandoc.Str(NB) end
      if a.t == "Str" and a.text:match("«$") then l[i] = pandoc.Str(NB) end
    end
  end
  return l
end
local tex = function(s) return pandoc.RawBlock("latex", s) end
-- Dans un bloc r ou python, les lignes « #> » sont la sortie attendue.
local NOM = { r = "R", python = "Python" }
local function CodeBlock(c)
  local L = c.classes[1]
  if not NOM[L] then return nil end
  local e, s = {}, {}
  for ligne in (c.text.."\n"):gmatch("(.-)\n") do
    if ligne:match("^#>") then s[#s+1] = ligne:gsub("^#> ?", "") else e[#e+1] = ligne end
  end
  local r = { tex("\\begin{entree"..NOM[L].."}"), pandoc.CodeBlock(table.concat(e, "\n"), pandoc.Attr("", {L})), tex("\\end{entree"..NOM[L].."}") }
  if #s > 0 then
    r[#r+1] = tex("\\begin{sortie}"); r[#r+1] = pandoc.CodeBlock(table.concat(s, "\n")); r[#r+1] = tex("\\end{sortie}")
  end
  return r
end
local CADRES = { attention=true, lecture=true, application=true, reperes=true, retenir=true, pas=true }
local function Div(d)
  for _, k in ipairs(d.classes) do if CADRES[k] then
    local t = d.attributes["titre"] or ""
    d.content:insert(1, tex("\\begin{"..k.."}{"..t:gsub("%%", "\\%%"):gsub("'", "’"):gsub(" ([:;!?»])", "~%1"):gsub("« ", "«~").."}"))
    d.content:insert(tex("\\end{"..k.."}"))
    return d.content
  end end
end
-- Un petit tableau hors flottant ne se coupe pas entre deux pages.
local function Pandoc(doc)
  local r = pandoc.List()
  for _, b in ipairs(doc.blocks) do
    if b.t == "Table" then
      local n = 0
      for _, c in ipairs(b.bodies) do n = n + #c.body end
      if n <= 14 then r:insert(tex("\\Needspace{"..math.floor(1.5 * n + 4).."\\baselineskip}")) end
    end
    r:insert(b)
  end
  doc.blocks = r
  return doc
end
return { { Inlines = Inlines }, { CodeBlock = CodeBlock, Div = Div }, { Pandoc = Pandoc } }
