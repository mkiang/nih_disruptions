## 18_build_validation_app.R ----
## 
## NOTE: Everything below the break was created with Claude Opus 4.8.
##
## Build the self-contained local webapp humans use to code the validation
## sample.
##
## Each human coder opens topic_validation/validation_app.html, labels
## every grant on_topic / borderline / not_on_topic against the frozen
## rubric, and exports a CSV (coder_id, row_id, label, rationale). See the
## page for instructions, but basically jsut double click on the file or
##   cd topic_validation && python3 -m http.server 8000
##   then open http://localhost:8000/validation_app.html
##   
## You need to do this before moving on to the next script or else just
## assume Sonnet 5 is the best LLM classifier. 
##
## Input:  data/validation_sample.parquet
## Output: topic_validation/validation_app.html


# Load the only three non-base packages this script actually needs: arrow to
# read the frozen validation sample from Parquet, jsonlite to serialize the
# per-grant data into the JSON that gets embedded in the HTML page, and here
# to build paths from the project root.
# Everything else below (assembling the data frame, string surgery, writing
# the file) is done with plain base R.
library(arrow)
library(jsonlite)
library(here)

## AI GENERATED CODE STARTS HERE 

# ---------------------------------------------------------------------------
# Build the coder-facing view of the validation sample.
#
# The app must be BLIND to anything that could bias a human's topic judgment,
# so we keep only the fields a coder needs to read and decide, and we drop the
# outcome, the sampling stratum, and the design weight entirely. The columns we
# keep are the row identifier, the IC and activity code (context), the matched
# category and terms, the match count, and the grant text (title, abstract,
# NIH index terms, and the public-health-relevance statement).
#
# Two of the columns can be missing. `matched_cats` is blank when no category
# label applies, so we fold blanks and NAs into the literal string "(none)".
# `index_terms` and `phr` become empty strings when missing so the JSON and the
# rendered page never surface a bare "NA".
samp <- read_parquet(here::here("data", "validation_sample.parquet"))
category <- ifelse(
    is.na(samp$matched_cats) | samp$matched_cats == "",
    "(none)",
    samp$matched_cats
)
app <- data.frame(
    row_id = samp$row_id,
    ic = samp$ic,
    activity = samp$activity,
    category = category,
    matched_terms = samp$matched_terms,
    n_matched = samp$n_matched,
    title = samp$title,
    abstract = samp$abstract,
    index_terms = ifelse(is.na(samp$index_terms), "", samp$index_terms),
    phr = ifelse(is.na(samp$phr), "", samp$phr),
    stringsAsFactors = FALSE
)

# Serialize the grants to a JSON array of one object per row. `auto_unbox`
# writes scalars instead of length-1 arrays, and `na = "string"` renders any
# remaining NA as the text "NA" rather than emitting invalid JSON.
grants_json <- toJSON(
    app,
    dataframe = "rows", auto_unbox = TRUE, na = "string"
)

# This JSON is embedded inside a <script> element in the HTML file. If any
# value contained the literal sequence "</" (say "</script>" appearing inside
# an abstract), the browser's HTML parser would close the script element early
# and corrupt the page. Escaping every "</" to "<\/" is harmless inside JSON
# (the parser reads "\/" as "/") but prevents that premature close.
grants_json <- gsub("</", "<\\/", grants_json, fixed = TRUE)

# ---------------------------------------------------------------------------
# The coding rubric shown to the human coders. This text is kept deliberately
# verbatim-identical to the instructions handed to the automated LLM
# classifier, so that humans and models code to exactly the same definition of
# on_topic / borderline / not_on_topic. If you change the wording here, change
# it in the classifier too, otherwise the human-vs-model agreement comparison
# stops being apples-to-apples.
RUBRIC <- paste(
    "Decide whether each grant is SUBSTANTIVELY about the screened topic its matched category represents.",
    "on_topic: a central aim IS the disfavored area (health equity/disparities as a primary aim;",
    "  LGBTQ+/sexual-and-gender-minority health; DEI or pipeline-diversity training; climate-and-health;",
    "  vaccine hesitancy/uptake; health misinformation).",
    "borderline: the term is topically real but peripheral or standard usage (sex/gender as a covariate",
    "  or biological variable; cohort 'diversity'; 'minority' as a demographic control; one recruitment",
    "  criterion among many).",
    "not_on_topic: spurious substring or unrelated sense (transgene, statistical 'bias', gene 'expression').",
    "When torn, choose the LOWER (more conservative) label.",
    sep = "\n"
)

# ---------------------------------------------------------------------------
# The entire single-page app below is one large raw-string HTML/CSS/JS
# template. It is fully self-contained: no server, no build step, no external
# assets. Two placeholders, __GRANTS_JSON__ and __RUBRIC__, are substituted
# with the real data further down. Everything between the r"----( and )----"
# delimiters is written to the .html file verbatim, so edit it with care.
tpl <- r"----(<!doctype html>
<html lang="en"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>NIH flag validation - coding</title>
<style>
 :root{--ok:#009E73;--bd:#E69F00;--no:#D55E00;--ink:#1a1a1a;--mut:#666;--line:#ddd}
 *{box-sizing:border-box} body{font:15px/1.5 -apple-system,Segoe UI,Roboto,Helvetica,Arial,sans-serif;
   color:var(--ink);margin:0;background:#f6f6f4}
 header{position:sticky;top:0;background:#fff;border-bottom:1px solid var(--line);padding:10px 16px;z-index:5}
 .row{display:flex;gap:12px;align-items:center;flex-wrap:wrap}
 .grow{flex:1 1 auto} input,button,textarea{font:inherit}
 input#coder{padding:6px 8px;border:1px solid var(--line);border-radius:6px;min-width:220px}
 .bar{height:6px;background:#eee;border-radius:4px;overflow:hidden;flex:1 1 auto}
 .bar>i{display:block;height:100%;background:var(--ok);width:0}
 main{max-width:860px;margin:16px auto;padding:0 16px}
 .help{max-width:860px;margin:14px auto 0;padding:12px 16px;background:#fffbe6;border:1px solid #f0e0a0;border-radius:10px;font-size:14px}
 .help ol{margin:8px 0 0;padding-left:20px} .help li{margin:5px 0}
 .help summary{cursor:pointer;font-weight:700;font-size:15px}
 .card{background:#fff;border:1px solid var(--line);border-radius:10px;padding:18px 20px}
 .meta{color:var(--mut);font-size:13px;margin-bottom:6px}
 .cat{display:inline-block;background:#eef;border:1px solid #ccd;border-radius:6px;padding:1px 8px;
   font-size:12px;color:#334;margin-right:6px}
 h2{font-size:19px;margin:6px 0 12px}
 .lbl{font-size:12px;font-weight:600;color:var(--mut);text-transform:uppercase;letter-spacing:.03em;margin:14px 0 4px}
 .lbl .hint{font-weight:400;text-transform:none;letter-spacing:0;color:var(--mut)}
 .abs{white-space:pre-wrap;max-height:460px;overflow:auto;background:#fafafa;border:1px solid #eee;border-radius:8px;padding:10px 12px}
 .idx{white-space:pre-wrap;max-height:180px;overflow:auto;background:#f4f6fb;border:1px solid #e2e6f0;border-radius:8px;padding:8px 12px;font-size:13px;color:#333}
 mark{background:#fff3a3;padding:0 1px;border-radius:2px}
 .terms{font-size:13px;color:#444;margin:10px 0} .terms b{color:#000}
 .zero{color:#b00;font-weight:600}
 textarea{width:100%;min-height:52px;margin-top:12px;padding:8px;border:1px solid var(--line);border-radius:6px}
 .btns{display:flex;gap:10px;margin-top:14px} .btns button{flex:1;padding:12px;border:2px solid transparent;
   border-radius:8px;cursor:pointer;font-weight:600;color:#fff}
 .b-ok{background:var(--ok)} .b-bd{background:var(--bd)} .b-no{background:var(--no)}
 .btns button.sel{outline:3px solid #000;outline-offset:2px}
 .nav{display:flex;gap:8px;justify-content:space-between;margin-top:14px}
 .nav button{padding:8px 14px;border:1px solid var(--line);background:#fff;border-radius:6px;cursor:pointer}
 .tools button{padding:6px 10px;border:1px solid var(--line);background:#fff;border-radius:6px;cursor:pointer}
 .kbd{font-size:12px;color:var(--mut);margin-top:8px}
 .done{background:var(--ok);color:#fff;padding:8px 12px;border-radius:8px;display:none;margin-top:10px}
 details{margin-top:10px;font-size:13px;color:#444} pre.r{white-space:pre-wrap;background:#fafafa;
   border:1px solid #eee;border-radius:6px;padding:8px}
</style></head>
<body>
<header>
 <div class="row">
  <label for="coder"><b>Your initials</b></label>
  <input id="coder" placeholder="e.g. R1" autocomplete="off">
  <span class="grow"></span>
  <span class="tools row">
   <button id="exp">Export CSV</button>
   <label class="tools"><button id="impBtn">Import CSV</button>
    <input id="imp" type="file" accept=".csv" style="display:none"></label>
  </span>
 </div>
 <div class="row" style="margin-top:8px">
  <span id="pos" class="meta"></span>
  <div class="bar"><i id="fill"></i></div>
  <span id="pct" class="meta"></span>
 </div>
</header>
<details class="help">
 <summary>READ FIRST: How to code these grants</summary>
 <ol>
  <li><b>Enter your initials</b> in the box at the top-left before you start (they label your export).</li>
  <li>Read the <b>title and abstract</b>, then decide whether the grant is <b>substantively about</b> the
      screened topic its matched category represents (full rubric at the bottom of the card). Click a
      button or press <b>1</b>/<b>2</b>/<b>3</b>: <b>On-topic</b> = a central aim is the disfavored area;
      <b>Borderline</b> = the term is present but peripheral (sex/gender as a covariate, a diverse cohort,
      "minority" as a control); <b>Not on-topic</b> = a spurious/unrelated sense ("transgene", statistical
      "bias", gene "expression"). <b>When torn, pick the lower/more conservative label.</b></li>
  <li><b>Base your decision on the title and abstract only.</b> The matched terms shown up top are the
      ones that appear in the title/abstract. Terms that matched only NIH index metadata or the PHR are
      listed in the collapsed <b>"Why it flagged"</b> box <b>below the coding buttons</b> &mdash; that box
      is FYI (why the flag fired), not part of your judgment.</li>
  <li><b>Some grants were flagged ONLY by their NIH index terms / PHR</b>, not by anything in the title or
      abstract. For those you will see <i>"no matched terms in the title or abstract"</i> up top and
      nothing highlighted in the abstract &mdash; that is expected. <b>Still judge only from the title and
      abstract</b> (these grants are often Not-on-topic or Borderline).</li>
  <li>Use the <b>Notes</b> box to say why &mdash; especially for Borderline calls or suspected false matches.</li>
  <li>Progress <b>autosaves in this browser</b>, but the <b>Export CSV</b> file is the record that counts:
      click <b>Export CSV</b> when you finish (and any time to back up), then send that file back.</li>
 </ol>
 <div style="margin-top:10px"><b>Screened topics</b> (the categories the keyword flag targets):
  <b>DEI</b> (diversity/equity/inclusion, health disparities) &middot;
  <b>Gender</b> (sex/gender, LGBTQ+, sexual &amp; gender minorities) &middot;
  <b>Climate change</b> (climate &amp; health) &middot;
  <b>Vaccine hesitancy</b> (vaccine uptake/confidence) &middot;
  <b>Misinformation</b> (health mis/disinformation).</div>
</details>
<main>
 <div id="doneMsg" class="done"></div>
 <div class="card" id="card">
  <div class="meta"><span id="rid"></span> &middot; <span id="icact"></span></div>
  <div id="cats"></div>
  <h2 id="title"></h2>
  <div class="terms">Matched terms in title/abstract (<span id="nm"></span>): <b id="terms"></b></div>
  <div class="lbl">Abstract <span class="hint">(base your decision on the title + abstract)</span></div>
  <div class="abs" id="abs"></div>
  <textarea id="note" placeholder="Optional note / rationale (esp. for borderline calls)"></textarea>
  <div class="btns">
   <button class="b-ok" data-l="on_topic">On-topic (1)</button>
   <button class="b-bd" data-l="borderline">Borderline (2)</button>
   <button class="b-no" data-l="not_on_topic">Not on-topic (3)</button>
  </div>
  <div class="nav">
   <button id="prev">&larr; Prev</button>
   <button id="nextun">Next uncoded</button>
   <button id="next">Next &rarr;</button>
  </div>
  <div class="kbd">Keys: 1 on-topic &middot; 2 borderline &middot; 3 not-on-topic &middot; &larr;/&rarr; navigate. Autosaves locally; Export CSV is the source of truth.</div>
  <details id="whybox"><summary>Why it flagged &mdash; NIH index terms &amp; PHR (FYI only, not part of your decision)</summary>
   <div id="addterms" class="terms"></div>
   <div class="lbl">NIH index terms</div>
   <div class="idx" id="idx"></div>
   <div id="phrwrap"><div class="lbl">PHR <span class="hint">(public health relevance statement)</span></div>
    <div class="idx" id="phr"></div></div>
  </details>
  <details><summary>Coding rubric &amp; screened topics (identical to the automated coders' instructions)</summary><pre class="r" id="rub"></pre></details>
 </div>
</main>

<script type="application/json" id="grants">__GRANTS_JSON__</script>
<script type="application/json" id="rubric">__RUBRIC__</script>
<script>
const G = JSON.parse(document.getElementById('grants').textContent);
document.getElementById('rub').textContent = JSON.parse(document.getElementById('rubric').textContent);
const N = G.length; let i = 0; let labels = {};
const $ = id => document.getElementById(id);
const key = () => 'nihval2::' + ($('coder').value.trim() || '_');   // v2 namespace: old (pre-rubric-fix) browser autosaves do NOT reload -> clean slate for re-coding

function load(){ try{ labels = JSON.parse(localStorage.getItem(key())||'{}'); }catch(e){ labels={}; } }
function save(){ try{ localStorage.setItem(key(), JSON.stringify(labels)); }catch(e){} }

// build a regex mirroring the flag rule (06): leading word boundary for stems/phrases (spaces treated
// flexibly across whitespace/hyphen/slash), both boundaries for all-caps acronyms.
function esc(s){ return String(s).replace(/[.*+?^${}()|[\]\\]/g,'\\$&'); }
function termRegex(term){
  const isAcro = !/\s/.test(term) && term===term.toUpperCase() && /[A-Za-z]/.test(term) && !/[a-z]/.test(term);
  const body = esc(term).replace(/\s+/g,'[\\s\\-\\/]+');
  try { return new RegExp('\\b'+body+(isAcro?'\\b':''),'ig'); }
  catch(e){ return new RegExp(esc(term),'ig'); }
}
function termList(termstr){
  return (termstr||'').split(/;\s*/).map(t=>t.trim()).filter(Boolean).sort((a,b)=>b.length-a.length);
}
function markInto(node, text, terms){
  node.textContent='';
  if(!text){ node.textContent='(none)'; return; }
  let iv=[];
  terms.forEach(t=>{ const re=termRegex(t); let m; while((m=re.exec(text))!==null){
    iv.push([m.index, m.index+m[0].length]); if(m.index===re.lastIndex) re.lastIndex++; } });
  if(!iv.length){ node.textContent=text; return; }
  iv.sort((a,b)=>a[0]-b[0]);
  let merged=[iv[0].slice()];
  for(let k=1;k<iv.length;k++){ const last=merged[merged.length-1];
    if(iv[k][0]<=last[1]) last[1]=Math.max(last[1],iv[k][1]); else merged.push(iv[k].slice()); }
  let pos=0;
  merged.forEach(([a,b])=>{ if(a>pos) node.appendChild(document.createTextNode(text.slice(pos,a)));
    const mk=document.createElement('mark'); mk.textContent=text.slice(a,b); node.appendChild(mk); pos=b; });
  if(pos<text.length) node.appendChild(document.createTextNode(text.slice(pos)));
}
function hitCounts(terms, hay){
  return terms.map(t=>{ const re=termRegex(t); let c=0,m; while((m=re.exec(hay))!==null){ c++; if(m.index===re.lastIndex) re.lastIndex++; }
    return {t, c}; });
}
function renderCounts(node, counts, emptyMsg){
  node.textContent='';
  if(!counts.length){ node.textContent=emptyMsg; return; }
  counts.forEach((o,k)=>{ if(k) node.appendChild(document.createTextNode('; '));
    const sp=document.createElement('span'); sp.textContent=o.t+' ('+o.c+')'; node.appendChild(sp); });
}

function progress(){
  const c=G.filter(g=>labels[g.row_id]&&labels[g.row_id].label).length;
  $('fill').style.width=(100*c/N)+'%'; $('pct').textContent=c+' / '+N+' coded';
  const dm=$('doneMsg'); if(c>=N){ dm.style.display='block'; dm.textContent='All '+N+' coded. Export CSV to save your work.'; }
  else dm.style.display='none';
}
function render(){
  const g=G[i]; $('rid').textContent=g.row_id; $('pos').textContent='Grant '+(i+1)+' of '+N;
  $('icact').textContent=g.ic+' / '+g.activity;
  const cats=$('cats'); cats.textContent='';
  String(g.category).split(/;\s*/).filter(Boolean).forEach(c=>{const s=document.createElement('span');s.className='cat';s.textContent=c;cats.appendChild(s);});
  const terms=termList(g.matched_terms);
  markInto($('title'), g.title||'', terms);
  markInto($('abs'), g.abstract||'', terms);
  markInto($('idx'), g.index_terms||'', terms);
  if(g.phr && String(g.phr).trim()){ $('phrwrap').style.display=''; markInto($('phr'), g.phr, terms); }
  else { $('phrwrap').style.display='none'; }
  // term counts: JUDGED text (title+abstract) up top; terms only in index/PHR go in the FYI box below
  const judgedHay=[g.title,g.abstract].filter(Boolean).join('  ');
  const fyiHay=[g.index_terms,g.phr].filter(Boolean).join('  ');
  const jc=hitCounts(terms, judgedHay).filter(o=>o.c>0);
  const fyiOnly=hitCounts(terms, fyiHay).filter(o=>o.c>0 && !jc.some(j=>j.t===o.t));
  $('nm').textContent=jc.length;
  renderCounts($('terms'), jc, '(no matched terms appear in the title or abstract — see "Why it flagged" below)');
  const addbox=$('addterms');
  if(fyiOnly.length){ addbox.style.display=''; addbox.textContent='Additional matched terms found only in the index terms / PHR: ';
    const b=document.createElement('b'); addbox.appendChild(b); renderCounts(b, fyiOnly, ''); }
  else { addbox.style.display='none'; }
  const rec=labels[g.row_id]||{}; $('note').value=rec.rationale||'';
  document.querySelectorAll('.btns button').forEach(b=>b.classList.toggle('sel', rec.label===b.dataset.l));
  progress();
}
function setLabel(l){
  const g=G[i]; labels[g.row_id]={label:l, rationale:$('note').value.trim()}; save();
  const nx=G.findIndex((x,j)=>j>i && !(labels[x.row_id]&&labels[x.row_id].label));
  i = nx>=0 ? nx : Math.min(i+1,N-1); render();
}
function go(d){ i=Math.max(0,Math.min(N-1,i+d)); render(); }
function nextUncoded(){ const nx=G.findIndex(x=>!(labels[x.row_id]&&labels[x.row_id].label)); if(nx>=0){i=nx;render();} }

function csvCell(s){ s=String(s==null?'':s); return /[",\n\r]/.test(s) ? '"'+s.replace(/"/g,'""')+'"' : s; }
function exportCSV(){
  const raw=$('coder').value.trim(); if(!raw){ alert('Enter your initials first (box at the top-left).'); return; }
  const cid = raw.startsWith('human_') ? raw : 'human_'+raw.replace(/[^A-Za-z0-9_]+/g,'').toLowerCase();
  let rows=[['coder_id','row_id','label','rationale']];
  G.forEach(g=>{ const r=labels[g.row_id]; if(r&&r.label) rows.push([cid,g.row_id,r.label,r.rationale||'']); });
  const csv=rows.map(r=>r.map(csvCell).join(',')).join('\r\n');
  const blob=new Blob([csv],{type:'text/csv'}); const a=document.createElement('a');
  a.href=URL.createObjectURL(blob); a.download='validation_'+cid+'.csv'; a.click();
}
function importCSV(file){
  const rd=new FileReader();
  rd.onload=e=>{ const lines=e.target.result.split(/\r?\n/).filter(Boolean);
    const hdr=lines.shift(); let n=0;
    lines.forEach(ln=>{ const c=parseCSVLine(ln); if(c.length>=3){ labels[c[1]]={label:c[2],rationale:c[3]||''}; n++; } });
    save(); render(); alert('Imported '+n+' labels.');
  }; rd.readAsText(file);
}
function parseCSVLine(ln){ const out=[]; let cur='',q=false;
  for(let k=0;k<ln.length;k++){ const ch=ln[k];
    if(q){ if(ch==='"'){ if(ln[k+1]==='"'){cur+='"';k++;} else q=false; } else cur+=ch; }
    else { if(ch===','){out.push(cur);cur='';} else if(ch==='"'){q=true;} else cur+=ch; } }
  out.push(cur); return out; }

document.querySelectorAll('.btns button').forEach(b=>b.onclick=()=>setLabel(b.dataset.l));
$('prev').onclick=()=>go(-1); $('next').onclick=()=>go(1); $('nextun').onclick=nextUncoded;
$('exp').onclick=exportCSV; $('impBtn').onclick=()=>$('imp').click();
$('imp').onchange=e=>{ if(e.target.files[0]) importCSV(e.target.files[0]); };
$('note').addEventListener('input',()=>{ const g=G[i]; const r=labels[g.row_id]; if(r){ r.rationale=$('note').value.trim(); save(); } });
$('coder').addEventListener('change',()=>{ try{localStorage.setItem('nihval2::_coder',$('coder').value.trim());}catch(e){} load(); render(); });
document.addEventListener('keydown',e=>{ if(e.target.tagName==='TEXTAREA'||e.target.tagName==='INPUT') return;
  if(e.key==='1')setLabel('on_topic'); else if(e.key==='2')setLabel('borderline'); else if(e.key==='3')setLabel('not_on_topic');
  else if(e.key==='ArrowLeft')go(-1); else if(e.key==='ArrowRight')go(1); });
try{ const _c=localStorage.getItem('nihval2::_coder'); if(_c) $('coder').value=_c; }catch(e){}  // restore initials so the right autosave namespace loads on reopen
load(); render();
</script>
</body></html>
)----"

# ---------------------------------------------------------------------------
# Splice the data into the template and write the page.
#
# We use base strsplit()/sub() with fixed = TRUE (literal, not regex) on
# purpose. The JSON payloads contain backslashes and dollar signs that a
# regex-based replacer would misread as backreferences and mangle; literal
# replacement leaves every byte exactly as it is.
#
# strsplit() returns a list, so we take [[1]] to get the two pieces of the
# template on either side of the __GRANTS_JSON__ placeholder, then paste the
# grants JSON between them. __RUBRIC__ occurs once, so a plain first-match
# sub() is enough for it.
parts <- strsplit(tpl, "__GRANTS_JSON__", fixed = TRUE)[[1]]
html <- paste0(parts[1], grants_json, parts[2])
rubric_json <- toJSON(RUBRIC, auto_unbox = TRUE)
html <- sub("__RUBRIC__", rubric_json, html, fixed = TRUE)

# Write the finished page. Create the output directory if it does not already
# exist (recursive, and quiet if it is already there), then write the HTML
# as-is. Open topic_validation/validation_app.html in any browser to code.
dir.create(
    here::here("topic_validation"),
    showWarnings = FALSE,
    recursive = TRUE
)
app_path <- here::here("topic_validation", "validation_app.html")
writeLines(html, app_path)
