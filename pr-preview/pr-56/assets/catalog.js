// Draws the home page map and the Pipelines, Metrics and Reports pages from
// data/catalog.json. No metric, report or package is named here, so a new
// component needs no change to this file. Each block runs only on its own page.
(async () => {
const $ = s => document.querySelector(s);
const esc = v => String(v ?? '').replace(/[&<>"']/g, c => '&#' + c.charCodeAt(0) + ';');
const root = $('.cat'); if (!root) return;
let cat;
try { const r = await fetch('data/catalog.json'); if (!r.ok) throw r; cat = await r.json(); }
catch { root.insertAdjacentHTML('afterbegin', '<p>The catalog could not be loaded. Reload the page to try again.</p>'); return; }
root.insertAdjacentHTML('beforeend', '<dialog id="dlg" aria-labelledby="dname"></dialog>');
const C = cat.components, by = Object.fromEntries(C.map(c => [c.key, c]));
const slug = k => 'c-' + k.toLowerCase().replace(/[^a-z0-9]+/g, '-');
const bySlug = Object.fromEntries(C.map(c => [slug(c.key), c]));
const stage = s => C.filter(c => c.stage === s);
const metrics = stage('metric'), reports = stage('report');
const plural = (n, w) => `${n} ${w}${n === 1 ? '' : 's'}`;
const uniq = a => [...new Set(a)];
const day = d => new Date(d.slice(0, 10) + 'T12:00').toLocaleDateString('en-US', {month: 'short', day: 'numeric', year: 'numeric'});

// Packages get a colour in order of size, so a new one picks up the next free hue.
const HUE = [3, 4, 0, 6, 2, 1, 5, 7, 8];
const wfPk = cat.packages.filter(p => p.workflows).sort((a, b) => b.workflows - a.workflows);
const col = Object.fromEntries(wfPk.map((p, i) => [p.name, `var(--s${HUE[i % HUE.length]})`]));
const hex = pkg => `<span class="hex" style="--c:${col[pkg] || 'var(--faint)'}"></span>`;

// -- Lineage: who makes a table, preferring the same package, then the standard ones.
const STD = ['gsm.mapping', 'gsm.reporting'];
const maker = (table, pkg) => { const m = C.filter(c => c.writes === table);
  return m.find(c => c.pkg === pkg) || m.find(c => STD.includes(c.pkg)) || null; };
const short = t => t.replace(/^(Raw|Mapped|Reporting|Analysis)_/, '').replace(/_/g, ' ');
const mapName = c => { const d = (c.description || '').replace(/\s*(Data )?Mapping$/i, '').replace(/ Data$/, ''); return d && d.length <= 36 ? d : c.id; };
const brk = v => esc(v).replace(/\//g, '/<wbr>');
const label = c => c.stage === 'mapping' ? mapName(c) : c.stage === 'reporting' ? c.id.replace(/_/g, ' ') : c.name;
function lineage(root) {
  const nodes = new Map(), edges = [];
  const raw = (t, kind) => { const id = kind + ':' + t; nodes.set(id, {id, kind, name: kind === 'raw' || /^(Mapped|Reporting)_/.test(t) ? short(t) : t, table: t}); return id; };
  const visit = c => { if (nodes.has(c.key)) return c.key;
    nodes.set(c.key, {id: c.key, kind: c.stage, c});
    for (const t of c.reads || []) {
      if (c.stage === 'metric' && !/^(Raw|Mapped)_/.test(t)) continue;
      const m = maker(t, c.pkg);
      edges.push([m ? visit(m) : raw(t, /^Raw_/.test(t) ? 'raw' : 'gap'), c.key]);
    }
    for (const k of c.metrics || []) { visit(by[k]);
      const res = maker('Reporting_Results', c.pkg);
      const direct = !(c.reads || []).some(t => t.startsWith('Reporting_Results'));
      edges.push([k, direct || !res ? c.key : visit(res)]); }
    return c.key; };
  visit(root); return {nodes, edges: uniq(edges.map(e => e.join('|'))).map(e => e.split('|'))};
}
const usedBy = c => c.stage === 'metric' ? reports.filter(r => (r.metrics || []).includes(c.key))
  : C.filter(o => o !== c && c.writes && (o.reads || []).includes(c.writes) && maker(c.writes, o.pkg) === c);

// -- Home
const STAGES = [['mapping', 'data mappings', 'pipelines.html'], ['metric', 'metrics', 'metrics.html'], ['reporting', 'reporting tables', 'pipelines.html'], ['report', 'reports', 'reports.html']];
const order = Object.fromEntries(wfPk.map((p, i) => [p.name, i]));
const rest = `Each hexagon is one workflow in a public package. Point at one to see what it connects to.`;
if ($('#map')) { $('#map').innerHTML = STAGES.map(([s, w, h]) => { const x = stage(s).sort((a, b) => order[a.pkg] - order[b.pkg]);
  return `<div class="stage"><a href="${h}"><b>${x.length}</b><span>${w}</span></a><div class="cells">${x.map(c =>
    `<a href="#${slug(c.key)}" data-k="${esc(c.key)}" style="--c:${col[c.pkg]}" aria-label="${esc(label(c))}, ${esc(c.pkg)}"></a>`).join('')}</div></div>`; }).join('') +
  `<div class="mapfoot"><p class="say small" id="say">${rest}</p><div class="legend">${wfPk.map(p => `<a href="packages.html">${hex(p.name)}${esc(p.name)}</a>`).join('')}</div></div>`;
{ const map = $('#map'), cells = [...map.querySelectorAll('[data-k]')];
  const on = e => { const a = e.target.closest('[data-k]'); if (!a) return off(); const c = by[a.dataset.k];
    const lit = new Set(lineage(c).nodes.keys()); const down = x => usedBy(x).forEach(u => { if (!lit.has(u.key)) { lit.add(u.key); down(u); } }); down(c);
    map.classList.add('on'); cells.forEach(x => x.classList.toggle('lit', lit.has(x.dataset.k)));
    $('#say').innerHTML = `<b style="color:var(--ink)">${esc(label(c))}</b> ${esc([c.level, c.pkg].filter(Boolean).join(', '))}`; };
  const off = () => { map.classList.remove('on'); $('#say').textContent = rest; };
  map.addEventListener('pointerover', on); map.addEventListener('pointerleave', off); map.addEventListener('focusin', on); map.addEventListener('focusout', off); } }

const shot = r => r.example?.url ? `<div class="shot"><img loading="lazy" src="assets/shots/${slug(r.key).slice(2)}.jpg" alt="Example of ${esc(r.name)}"></div>`
  : `<div class="shot none" style="--c:${col[r.pkg]}"><div><span class="hex"></span>${r.example?.status === 'source' ? 'Example written, not published yet' : 'No example yet'}</div></div>`;
const repCard = r => `<a class="cd rep" href="#${slug(r.key)}">${shot(r)}<div class="t"><h3>${esc(r.name)}</h3>${r.description && r.description !== r.name ? `<p class="small">${esc(r.description)}</p>` : ''}<span class="mono">${hex(r.pkg)}${esc(r.pkg)}</span></div></a>`;
if ($('#homegal')) {
// One published example per package, largest packages first.
$('#homegal').innerHTML = wfPk.map(p => reports.find(r => r.pkg === p.name && r.example?.url)).filter(Boolean).slice(0, 3).map(repCard).join('');
$('#allrep').textContent = `All ${reports.length} reports`;
$('#rel').innerHTML = cat.releases.slice(0, 7).map(r => `<li><span class="mono soft">${day(r.date)}</span><a href="${esc(r.url)}">${esc(r.pkg)}</a><span class="mono soft">${esc(r.tag)}</span></li>`).join('');
}
if ($('#stamp')) $('#stamp').textContent = `Catalog built ${day(cat.generated)} from ${wfPk.length} packages on GitHub.`;

// -- Filters
const opts = (all, vals) => `<option value="">${all}</option>` + vals.map(v => `<option>${esc(v)}</option>`).join('');
const DOMAIN = Object.fromEntries(stage('mapping').filter(c => c.pkg !== 'gsm.mapping').concat(stage('mapping').filter(c => c.pkg === 'gsm.mapping')).map(c => [c.writes, label(c)]));
const dom = t => DOMAIN[t] || short(t);
// A metric belongs with its first input that isn't just the participant list.
const POP = /^Mapped_(SUBJ|Subjects|ENROLL|VISIT|Visit)$/;
const home = m => { const r = (m.reads || []).filter(t => t.startsWith('Mapped_')); return r.find(t => !POP.test(t)) || r[0]; };
const groupOf = m => home(m) ? dom(home(m)) : 'Built from other metrics';
if ($('#mbar')) {
$('#mbar').innerHTML = `<label>Search<input id="mq" type="search" placeholder="Name, ID or definition"></label><label>Level<select id="ml">${opts('All levels', uniq(metrics.map(m => m.level).filter(Boolean)))}</select></label><label>Package<select id="mp">${opts('All packages', uniq(metrics.map(m => m.pkg)))}</select></label><label>Data<select id="md">${opts('All data', uniq(metrics.map(groupOf)).sort())}</select></label>`;
function drawMetrics() {
  const q = $('#mq').value.toLowerCase(), l = $('#ml').value, p = $('#mp').value, d = $('#md').value;
  const hit = metrics.filter(m => (!l || m.level === l) && (!p || m.pkg === p) && (!d || groupOf(m) === d) &&
    (!q || [m.id, m.name, m.abbr, m.numerator, m.denominator, m.model, m.pkg].join(' ').toLowerCase().includes(q)));
  const fam = Object.groupBy ? Object.groupBy(hit, m => m.abbr || m.key) : hit.reduce((o, m) => ((o[m.abbr || m.key] ||= []).push(m), o), {});
  const fams = Object.values(fam), grp = {};
  fams.forEach(f => (grp[groupOf(f[0])] ||= []).push(f));
  $('#mcount').textContent = `${plural(fams.length, 'distinct metric')}, ${plural(hit.length, 'version')} across levels and packages`;
  $('#mlist').innerHTML = Object.entries(grp).sort((a, b) => b[1].length - a[1].length).map(([g, fs]) => `<section class="grp"><h2>${esc(g)}<span class="mono soft">${fs.length}</span></h2>${fs.map(f => {
    const m = f[0], vers = Object.values(f.reduce((o, x) => ((o[x.pkg + '|' + x.model] ||= []).push(x), o), {}));
    return `<div class="met"><div><b>${esc(m.name.replace(/ \((Study|Subject)\)$/, ''))}</b>${m.abbr ? ` <span class="mono soft">${esc(m.abbr)}</span>` : ''}</div><div class="small">${m.numerator ? esc(m.numerator) + (m.denominator ? ' ÷ ' + esc(m.denominator) : '') : 'Definition not in the metadata'}</div><div>${vers.map(v =>
      `<div class="ver"><span class="small">${hex(v[0].pkg)}<span>${esc(v[0].pkg)}${v[0].model ? ', ' + esc(v[0].model) : ''}</span></span><span class="chips">${v.map(x => `<a class="chip" href="#${slug(x.key)}" title="${esc(x.id)}">${esc(x.level || x.id)}</a>`).join('')}</span></div>`).join('')}</div></div>`; }).join('')}</section>`).join('') || '<p>No metrics match. Clear a filter to see more.</p>';
}
$('#mbar').addEventListener('input', drawMetrics); drawMetrics();
}
if ($('#rbar')) {
$('#rbar').innerHTML = `<label>Search<input id="rq" type="search" placeholder="Name or description"></label><label>Package<select id="rp">${opts('All packages', uniq(reports.map(r => r.pkg)))}</select></label><label>Example<select id="re"><option value="">Any</option><option value="y">Live example</option><option value="n">No live example</option></select></label>`;
function drawReports() {
  const q = $('#rq').value.toLowerCase(), p = $('#rp').value, e = $('#re').value;
  const hit = reports.filter(r => (!p || r.pkg === p) && (!e || (e === 'y') === !!r.example?.url) && (!q || [r.id, r.name, r.description].join(' ').toLowerCase().includes(q)))
    .sort((a, b) => order[a.pkg] - order[b.pkg]);
  $('#rcount').textContent = plural(hit.length, 'report'); $('#rlist').innerHTML = hit.map(repCard).join('') || '<p>No reports match. Clear a filter to see more.</p>';
}
$('#rbar').addEventListener('input', drawReports); drawReports();
}

// -- Pipelines
let pipeTo = null;
if ($('#pbody')) {
const sorted = [...reports].sort((a, b) => order[a.pkg] - order[b.pkg]);
const sum = r => { const n = [...lineage(r).nodes.values()], raws = n.filter(x => x.kind === 'raw').length, ms = n.filter(x => x.kind === 'metric').length;
  return [raws && plural(raws, 'dataset'), ms && plural(ms, 'metric')].filter(Boolean).join(', ') || 'Takes a prepared dataset'; };
const pks = uniq(sorted.map(r => r.pkg));
$('#plist').innerHTML = pks.map(p => `<h3>${hex(p)}${esc(p)}</h3>` + sorted.filter(r => r.pkg === p).map(r => `<button data-r="${esc(r.key)}"><span>${esc(r.name)}</span><span class="small">${sum(r)}</span></button>`).join('')).join('');
$('#pick').innerHTML = pks.map(p => `<optgroup label="${esc(p)}">${sorted.filter(r => r.pkg === p).map(r => `<option value="${esc(r.key)}">${esc(r.name)}</option>`).join('')}</optgroup>`).join('');
const COLS = [['raw', 'Raw data'], ['mapping', 'Mapped data'], ['metric', 'Metrics'], ['reporting', 'Reporting tables'], ['report', 'Report']];
let flow = null, cur = null;
const HOW = {level: r => `every ${(by[r.metrics[0]].level || '').toLowerCase()}-level metric in ${r.pkg}`, workflow: () => 'the metrics named in its workflow', code: () => 'metrics named in its workflow or R code', only: r => `every metric in ${r.pkg}, as its only report`};
function drawPipe(key) {
  cur = key; const r = by[key], L = lineage(r); flow = L;
  document.querySelectorAll('#plist button').forEach(b => b.dataset.r === key ? b.setAttribute('aria-current', 'true') : b.removeAttribute('aria-current')); $('#pick').value = key;
  const cols = COLS.map(([k, t]) => [t, [...L.nodes.values()].filter(n => n.kind === k || (n.kind === 'gap' && k === (n.table.startsWith('Reporting') ? 'reporting' : 'mapping')))]).filter(c => c[1].length);
  $('#pbody').innerHTML = `<div class="phead"><div><h2>${esc(r.name)}</h2>${r.description && r.description !== r.name ? `<p class="soft">${esc(r.description)}</p>` : ''}<p class="small">${r.metrics?.length ? 'Shows ' + esc(HOW[r.metricsHow](r)) + '.' : 'Its metadata does not name any metrics.'}</p></div><div class="acts">${r.example?.url ? `<a class="bt" href="${esc(r.example.url)}">Open the example</a>` : ''}<a class="bt ghost" href="#${slug(key)}">Details</a></div></div>
  <div class="flow"><div class="cols${cols.some(c => c[1].length > 12) ? ' tall' : ''}" style="--n:${cols.length}"><svg aria-hidden="true"></svg>${cols.map(([t, ns]) => `<div class="cx"><h3>${t}</h3>${ns.map(n => n.c ? `<button class="node" data-n="${esc(n.id)}">${hex(n.c.pkg)}<span>${brk(label(n.c))}</span></button>` : `<div class="node ${n.kind}" data-n="${esc(n.id)}"${n.kind === 'gap' ? ' title="No public package makes this table"' : ''}><span>${esc(n.name)}</span></div>`).join('')}</div>`).join('')}</div></div>
  ${[...L.nodes.values()].some(n => n.kind === 'gap') ? '<p class="small" style="margin-top:.6rem">Dashed boxes are inputs that no standard workflow makes, so you supply them yourself.</p>' : ''}`;
  wires();
}
function wires() {
  const g = $('.cols'); if (!g || !g.offsetWidth) return; const o = g.getBoundingClientRect(), at = {};
  g.querySelectorAll('[data-n]').forEach(e => { const b = e.getBoundingClientRect(); at[e.dataset.n] = {l: b.left - o.left, r: b.right - o.left, y: b.top - o.top + b.height / 2}; });
  g.querySelector('svg').innerHTML = flow.edges.map(([a, b]) => { const p = at[a], q = at[b]; if (!p || !q) return '';
    const same = q.l < p.r, x2 = same ? q.r : q.l, k = same ? 26 : Math.max(18, (x2 - p.r) / 2);
    return `<path data-e="${esc(a)}|${esc(b)}" d="M${p.r} ${p.y}C${p.r + k} ${p.y} ${same ? x2 + k : x2 - k} ${q.y} ${x2} ${q.y}"/>`; }).join('');
}
const flowWatch = new ResizeObserver(wires); flowWatch.observe($('#pbody'));
document.fonts?.ready.then(wires);
{ const b = $('#pbody');
  const on = e => { const n = e.target.closest('[data-n]'), g = $('.cols'); if (!g) return; if (!n) return g.classList.remove('on');
    const lit = new Set([n.dataset.n]), le = new Set();
    const go = (id, i) => flow.edges.forEach(x => { if (x[i] === id) { const k = x.join('|'); if (!le.has(k)) { le.add(k); lit.add(x[1 - i]); go(x[1 - i], i); } } }); go(n.dataset.n, 0); go(n.dataset.n, 1);
    g.classList.add('on'); g.querySelectorAll('[data-n]').forEach(x => x.classList.toggle('lit', lit.has(x.dataset.n))); g.querySelectorAll('path').forEach(x => x.classList.toggle('lit', le.has(x.dataset.e))); };
  const off = () => $('.cols')?.classList.remove('on');
  b.addEventListener('pointerover', on); b.addEventListener('pointerleave', off); b.addEventListener('focusin', on); b.addEventListener('focusout', off);
  b.addEventListener('click', e => { const n = e.target.closest('button[data-n]'); if (n) location.hash = slug(n.dataset.n); }); }
const pick = k => { history.replaceState(null, '', '#p-' + slug(k).slice(2)); drawPipe(k); };
$('#plist').addEventListener('click', e => { const b = e.target.closest('[data-r]'); if (b) pick(b.dataset.r); });
$('#pick').addEventListener('change', e => pick(e.target.value));
// Open on the report that draws on most kinds of step while still fitting a screen.
const start = [...sorted].filter(r => r.example?.url).sort((a, b) => { const s = r => { const n = [...lineage(r).nodes.values()]; return uniq(n.map(x => x.kind)).length * 100 - Math.abs(n.length - 20); }; return s(b) - s(a); })[0];
pipeTo = key => drawPipe(key || cur || start.key);
}

// -- Detail panel
const STAT = {released: 'In the latest release', changed: 'Released, with unreleased changes', new: 'In development, not released yet', unreleased: 'Package has no release yet'};
const FLAG = {'-2': '#e2867f', '-1': '#efc97f', 0: '#a9d39a', 1: '#efc97f', 2: '#e2867f'};
const KIND = {mapping: 'Data mapping', metric: 'Metric', reporting: 'Reporting table', report: 'Report', other: 'Workflow'};
const links = a => `<div class="chips">${a.map(c => `<a class="chip" href="#${slug(c.key)}">${hex(c.pkg)}${esc(label(c))}${c.stage === 'metric' && c.level ? ', ' + esc(c.level.toLowerCase()) : ''}</a>`).join('')}</div>`;
function detail(c) {
  const inputs = (c.reads || []).map(t => { const m = maker(t, c.pkg); return m ? `<a class="chip" href="#${slug(m.key)}">${hex(m.pkg)}${esc(label(m))}</a>` : `<span class="chip">${esc(t.startsWith('Raw_') ? short(t) + ' (raw)' : t)}</span>`; });
  const facts = [['Level', c.level], ['Scored with', c.model], ['Score', c.score], ['Minimum data', c.accrual != null && `${c.accrual}${c.accrualMetric ? ' (' + c.accrualMetric.toLowerCase() + ')' : ''}`], ...Object.entries(c.settings || {}).map(([k, v]) => [k, v]), ['Status', STAT[c.status] + (c.active ? '' : '. Switched off by default')]].filter(f => f[1] || f[1] === 0);
  const t = c.threshold || [], f = c.flag || [], ok = t.length && f.length === t.length + 1, u = usedBy(c);
  $('#dlg').innerHTML = `<div class="d"><div class="dtop"><span class="small">${hex(c.pkg)} ${KIND[c.stage]} in ${esc(c.pkg)}</span><button class="x" aria-label="Close">×</button></div>
  <div><h2 id="dname">${esc(label(c))}</h2><p class="mono soft" style="margin-top:.3rem">${esc(c.id)}</p>${c.description && c.description !== label(c) && (c.stage !== 'mapping' || label(c) === c.id) ? `<p class="soft" style="margin-top:.5rem">${esc(c.description)}</p>` : ''}</div>
  ${c.stage === 'report' ? `${c.example?.url ? `<a href="${esc(c.example.url)}">${shot(c)}</a>` : ''}<div class="acts">${c.example?.url ? `<a class="bt" href="${esc(c.example.url)}">Open the example</a>` : ''}<a class="bt ghost" href="pipelines.html#p-${slug(c.key).slice(2)}">Trace the pipeline</a></div>` : ''}
  ${c.numerator ? `<div class="frac"><span>${esc(c.numerator)}</span>${c.denominator ? `<span>${esc(c.denominator)}</span>` : ''}</div>` : ''}
  <dl class="facts">${facts.map(([k, v]) => `<dt>${esc(k)}</dt><dd>${esc(v)}</dd>`).join('')}</dl>
  ${ok ? `<div><h3>When it flags</h3><div class="flags">${f.map(x => `<span style="background:${FLAG[x] || '#cfd4da'}">${x > 0 ? '+' + x : x}</span>`).join('')}</div><div class="cuts">${t.map((x, i) => `<i style="${i ? '' : 'margin-left:' + 50 / f.length + '%'}${i === t.length - 1 ? ';margin-right:' + 50 / f.length + '%' : ''}">${x}</i>`).join('')}</div><p class="small">Flag value above, score cut-offs below.</p></div>` : ''}
  ${inputs.length ? `<div><h3>Needs</h3><div class="chips">${inputs.join('')}</div></div>` : ''}
  ${c.metrics?.length ? `<div><h3>Shows ${plural(c.metrics.length, 'metric')}</h3>${links(c.metrics.map(k => by[k]))}</div>` : ''}
  ${u.length ? `<div><h3>${c.stage === 'metric' ? 'Shown in' : 'Used by'}</h3>${links(u)}</div>` : ''}
  <div><h3>Load it in R</h3><pre>wf &lt;- workr::MakeWorkflowList(
  strNames   = "${esc(c.path.split('/').pop().replace(/\.ya?ml$/, ''))}",
  strPath    = "${esc(c.path.replace(/^inst\//, '').replace(/\/[^/]+$/, ''))}",
  strPackage = "${esc(c.pkg)}"
)</pre></div>
  <div><h3>${plural((c.steps || []).length, 'step')}</h3><ol class="fn">${(c.steps || []).map(s => `<li><code>${esc(s.fn)}</code><span class="mono soft">${esc(s.output)}</span></li>`).join('')}</ol></div>
  <p><a href="${esc(c.url)}">View the workflow file on GitHub</a></p></div>`;
  $('#dlg').scrollTop = 0; if (!$('#dlg').open) $('#dlg').showModal();
}
// -- Links: #c-package-id opens a component on any page, #p-package-id picks a pipeline
const close = () => { history.pushState(null, '', location.pathname + location.search); $('#dlg').close(); };
$('#dlg').addEventListener('click', e => { if (e.target.id === 'dlg' || e.target.closest('.x')) close(); });
$('#dlg').addEventListener('cancel', e => { e.preventDefault(); close(); });
function route() {
  const h = location.hash.slice(1);
  if (bySlug[h]) { pipeTo?.(); return detail(bySlug[h]); }
  if ($('#dlg').open) $('#dlg').close();
  pipeTo?.(bySlug['c-' + h.slice(2)]?.key);
}
addEventListener('hashchange', route); addEventListener('popstate', route); route();
})();
