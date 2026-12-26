-- Fabrique la carte, le catalogue, les fiches de volume, les parcours, les ponts
-- et les références à partir des fichiers de donnees/.
local M, V, REF, SUITE = {}, {}, {}, {}
local ORDRE = {}
local S = function(x) return x and pandoc.utils.stringify(x) or "" end
local T = function(x) return (S(x):gsub("&","&amp;"):gsub("<","&lt;"):gsub('"',"&quot;")) end
local ETAT = {disponible="Disponible", preparation="En préparation", prevu="Prévu"}
local NIV = {"L1","L2","L3","M1","M2","Doctorat","Post-doctorat"}

local function rac()
  local o = quarto and quarto.project and quarto.project.offset or "."
  return (o == "" or o == ".") and "" or o.."/"
end
-- Le chiffre romain reste sur la ligne du titre.
local function TI(v) return (T(v.titre):gsub(" (I+)$", "\u{a0}%1")) end
local function url(id) return rac().."manuels/"..id..".html" end
local function lien(id) return '<a href="'..url(id)..'">'..TI(V[id])..'</a>' end
local function liste(xs, cls)
  local h = {}
  for _, x in ipairs(xs or {}) do h[#h+1] = '<li>'..T(x)..'</li>' end
  return '<ul'..(cls and ' class="'..cls..'"' or '')..'>'..table.concat(h)..'</ul>'
end

local function preparer(m)
  M = m
  for _, c in ipairs(m.collections or {}) do for _, v in ipairs(c.volumes) do
    local id = S(v.id); V[id] = v; v.coll = c; ORDRE[#ORDRE+1] = id; SUITE[id] = SUITE[id] or {}
    for _, p in ipairs(v.prerequis or {}) do local k = S(p); SUITE[k] = SUITE[k] or {}; table.insert(SUITE[k], id) end
  end end
  for _, r in ipairs(m.bibliographie or {}) do REF[S(r.id)] = r end
end

local function ids(xs) local t = {}; for _, x in ipairs(xs or {}) do t[#t+1] = S(x) end; return table.concat(t, " ") end

local function carte()
  local h = {'<div class="itineraires" role="group" aria-label="Choisir un itinéraire">'}
  for i, p in ipairs(M.itineraires) do
    h[#h+1] = '<button type="button" data-volumes="'..ids(p.volumes)..'" data-texte="'..T(p.texte)..'" aria-pressed="'..(i==1 and "true" or "false")..'">'..T(p.nom)..'</button>'
  end
  h[#h+1] = '<button type="button" data-volumes="" data-texte="Tous les volumes, sans itinéraire." aria-pressed="false">Toute la carte</button></div><p class="itineraire-texte" aria-live="polite">'..T(M.itineraires[1].texte)..'</p>'
  h[#h+1] = '<div class="carte"><svg class="trace" aria-hidden="true"><path></path></svg><div class="tete"><span></span>'
  for _, n in ipairs(NIV) do h[#h+1] = '<span>'..(n:gsub("^Post%-doctorat$", '<span class="long">Post-doctorat</span><span class="court">PD</span>'):gsub("^Doctorat$", '<span class="long">Doctorat</span><span class="court">D</span>'))..'</span>' end
  h[#h+1] = '</div>'
  for _, c in ipairs(M.collections) do
    h[#h+1] = '<div class="rang"><h2><a href="'..rac()..'manuels/index.html#'..S(c.id)..'">'..T(c.nom)..'</a></h2>'
    for _, n in ipairs(NIV) do
      h[#h+1] = '<div class="case">'
      for _, v in ipairs(c.volumes) do if S(v.niveau) == n then
        local id = S(v.id)
        h[#h+1] = '<a class="pt '..S(v.etat)..'" id="pt-'..id..'" href="'..url(id)..'" data-id="'..id..'" data-sujet="'..T(v.sujet)..'" data-niveau="'..n..'" data-etat="'..ETAT[S(v.etat)]..'" data-pre="'..ids(v.prerequis)..'"><i aria-hidden="true"></i><span>'..TI(v)..'</span></a>'
      end end
      h[#h+1] = '</div>'
    end
    h[#h+1] = '</div>'
  end
  h[#h+1] = '</div><div class="fiche" aria-live="polite"><p class="legende"><i class="r plein" aria-hidden="true"></i> paru <i class="r demi" aria-hidden="true"></i> en cours <i class="r" aria-hidden="true"></i> prévu. Choisissez un point : son sujet et ce qu’il faut savoir avant s’affichent ici.</p></div>'
  return table.concat(h)
end

local function catalogue()
  local h = {}
  for _, c in ipairs(M.collections) do
    h[#h+1] = '<section class="collection" id="'..S(c.id)..'"><header><h2>'..T(c.nom)..'</h2><p>'..T(c.resume)..'</p></header><ul>'
    for _, v in ipairs(c.volumes) do
      local e = S(v.etat)
      h[#h+1] = '<li class="'..e..'" data-etat="'..e..'" data-niveau="'..S(v.niveau)..'"><i aria-hidden="true"></i><a href="'..url(S(v.id))..'">'..T(v.titre)..'</a><span class="sujet">'..T(v.sujet)..'</span><span class="niv">'..S(v.niveau)..'</span><span class="etat">'..(v.ailleurs and "Dans "..S(v.ailleurs.site) or ETAT[e])..'</span></li>'
    end
    h[#h+1] = '</ul></section>'
  end
  return table.concat(h)
end

local function reference(k)
  local r = REF[k]; if not r then error("Référence inconnue : "..k) end
  local t = '<span class="aut">'..T(r.auteurs)..' ('..S(r.annee)..').</span> '
  local ti = '<cite>'..T(r.titre)..'</cite>'
  if r.doi then ti = '<a href="https://doi.org/'..S(r.doi)..'">'..ti..'</a>' end
  return t..ti..'. '..T(r.source)..'.'
end

local function volume(d)
  local id = d.attributes["volume"]; local v = V[id]
  if not v then error("Volume inconnu : "..tostring(id)) end
  local e = S(v.etat)
  local h = {'<p class="fil"><a href="'..rac()..'manuels/index.html">Manuels</a> / <a href="'..rac()..'manuels/index.html#'..S(v.coll.id)..'">'..T(v.coll.nom)..'</a></p>'}
  h[#h+1] = '<dl class="carton"><div><dt>Niveau</dt><dd>'..S(v.niveau)..'</dd></div><div><dt>État</dt><dd>'..(v.ailleurs and "Dans "..S(v.ailleurs.site) or ETAT[e])..'</dd></div><div><dt>Langages</dt><dd>R et Python</dd></div>'
  if v.pages then h[#h+1] = '<div><dt>Pages</dt><dd>'..S(v.pages)..'</dd></div>' end
  h[#h+1] = '</dl>'
  if v.pdf then h[#h+1] = '<p><a class="action" href="'..rac()..'telechargements/'..S(v.pdf)..'">'..(e == "disponible" and "Ouvrir le manuel (PDF)" or "Lire les chapitres parus (PDF)")..'</a></p>' end
  h[#h+1] = '<div class="deux-tiers"><section><h2>Programme</h2>'
  if v.ailleurs then h[#h+1] = '<p>Ce sujet s’écrit dans une autre bibliothèque : <a class="action" href="'..S(v.ailleurs.adresse)..'">Ouvrir '..T(v.ailleurs.site)..'</a></p><p class="note">Le programme ci-dessous était le plan de départ ; il est développé là-bas.</p>'
  elseif e == "prevu" then h[#h+1] = '<p class="note">Ce volume n’est pas encore rédigé. Le programme peut changer.</p>' end
  if e == "preparation" then h[#h+1] = '<p class="note">Volume en cours de rédaction. Les chapitres parus sont en bleu.</p>' end
  h[#h+1] = '<ol class="programme">'
  local parus = tonumber(S(v.chapitres_parus)) or 0
  for i, x in ipairs(v.chapitres) do h[#h+1] = '<li'..(i <= parus and ' class="paru"' or '')..'>'..((i <= parus and v.pages_chapitres and v.pdf) and '<a href="'..rac()..'telechargements/'..S(v.pdf)..'#page='..S(v.pages_chapitres[i])..'">'..T(x)..'</a>' or T(x))..'</li>' end
  h[#h+1] = '</ol></section><section class="voisins">'
  local function bloc(titre, xs, vide)
    h[#h+1] = '<h2>'..titre..'</h2>'
    if #xs == 0 then h[#h+1] = '<p>'..vide..'</p>'; return end
    h[#h+1] = '<ul class="liens">'
    for _, k in ipairs(xs) do h[#h+1] = '<li>'..lien(S(k))..' <span>'..S(V[S(k)].niveau)..'</span></li>' end
    h[#h+1] = '</ul>'
  end
  bloc("À lire avant", v.prerequis or {}, "Aucun prérequis dans la bibliothèque.")
  bloc("Ouvre sur", SUITE[id] or {}, "Un volume d’arrivée : la suite est dans les articles de recherche.")
  h[#h+1] = '</section></div><div class="ponts-volume"><section><h2>En économétrie</h2>'..liste(v.econometrie)..'</section><section><h2>En apprentissage et en IA</h2>'..liste(v.ia)..'</section></div>'
  h[#h+1] = '<section><h2>Références de départ</h2><ul class="biblio">'
  for _, k in ipairs(v.references) do h[#h+1] = '<li>'..reference(S(k))..'</li>' end
  h[#h+1] = '</ul></section>'
  return table.concat(h)
end

local function parcours()
  local h = {}
  for _, p in ipairs(M.itineraires) do
    h[#h+1] = '<section class="itin" id="'..S(p.id)..'"><header><h2>'..T(p.nom)..'</h2><p>'..T(p.texte)..'</p></header><ol>'
    for _, k in ipairs(p.volumes) do local v = V[S(k)]
      h[#h+1] = '<li class="'..S(v.etat)..'">'..lien(S(k))..' <span class="niv">'..S(v.niveau)..'</span><span class="sujet">'..T(v.sujet)..'</span></li>' end
    h[#h+1] = '</ol></section>'
  end
  return table.concat(h)
end

local function niveaux()
  local h = {'<div class="niveaux">'}
  for _, n in ipairs(NIV) do
    h[#h+1] = '<section><h3>'..n..'</h3><ul>'
    for _, id in ipairs(ORDRE) do if S(V[id].niveau) == n then h[#h+1] = '<li>'..lien(id)..'</li>' end end
    h[#h+1] = '</ul></section>'
  end
  h[#h+1] = '</div>'; return table.concat(h)
end

local function ponts()
  local h = {}
  for _, c in ipairs(M.collections) do
    h[#h+1] = '<section class="pont" id="'..S(c.id)..'"><h2>'..T(c.nom)..'</h2><div class="defile"><table><thead><tr><th scope="col">Volume</th><th scope="col">En économétrie</th><th scope="col">En apprentissage et en IA</th></tr></thead><tbody>'
    for _, v in ipairs(c.volumes) do h[#h+1] = '<tr><th scope="row">'..lien(S(v.id))..'</th><td>'..liste(v.econometrie)..'</td><td>'..liste(v.ia)..'</td></tr>' end
    h[#h+1] = '</tbody></table></div></section>'
  end
  return table.concat(h)
end

local function references()
  local U = {}
  for _, id in ipairs(ORDRE) do for _, k in ipairs(V[id].references) do local s = S(k); U[s] = U[s] or {}; table.insert(U[s], lien(id)) end end
  local h = {'<ul class="biblio chrono">'}
  for _, r in ipairs(M.bibliographie) do local k = S(r.id)
    h[#h+1] = '<li id="'..k..'">'..reference(k)..'<span class="usage">'..table.concat(U[k] or {}, ", ")..'</span></li>' end
  h[#h+1] = '</ul>'; return table.concat(h)
end

local function compte()
  local n, ch, d, enc = 0, 0, 0, {}
  for _, id in ipairs(ORDRE) do n = n + 1; ch = ch + #V[id].chapitres; if S(V[id].etat) == "disponible" then d = d + 1 elseif S(V[id].etat) == "preparation" then enc[#enc+1] = lien(id) end end
  local paru = d == 0 and "Aucun volume n’est encore complet" or (d == 1 and "Un seul est complet" or d.." sont complets")
  return '<p>Le programme compte '..#M.collections..' collections, '..n..' volumes et '..ch..' chapitres. '..paru..'.'..(#enc > 0 and ' En cours de rédaction : '..table.concat(enc, ", ")..'.' or '')..'</p>'
end

local F = {carte=carte, catalogue=catalogue, volume=volume, parcours=parcours, niveaux=niveaux, ponts=ponts, references=references, compte=compte}
return {
  {Meta = function(m)
    preparer(m)
    quarto.doc.add_html_dependency({name="statproba", version="1", scripts={
      {path="../js/lois.js", afterBody=true}, {path="../js/figures.js", afterBody=true}, {path="../js/carte.js", afterBody=true}}})
  end},
  {Div = function(d) for k, f in pairs(F) do if d.classes:includes("auto-"..k) then return pandoc.RawBlock("html", f(d)) end end end}
}
