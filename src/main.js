import 'leaflet/dist/leaflet.css';
import './style.css';
import L from 'leaflet';
import {
  Chart, BarController, BarElement, LineController, LineElement, PointElement,
  CategoryScale, LinearScale, Tooltip, Legend,
} from 'chart.js';
import pkg from '../package.json';
import { loadMeta, loadTrends, loadPopulation, loadSections, loadProvinces } from './data.js';
import {
  TOTAL, indexSections, rowValue, rowPercent, byMunicipality, measure,
  provinceAggregate, nationalAggregate, quantileBreaks, classOf,
} from './stats.js';
import { buildKml } from './kml.js';
import { findFeature } from './geo.js';
import { Picker } from './picker.js';
import { currentPosition, saveTextFile, onBackButton, exitApp, hapticTap } from './native.js';

Chart.register(BarController, BarElement, LineController, LineElement, PointElement, CategoryScale, LinearScale, Tooltip, Legend);

const $ = (id) => document.getElementById(id);
const nf = new Intl.NumberFormat('es-ES');
const pf = new Intl.NumberFormat('es-ES', { minimumFractionDigits: 2, maximumFractionDigits: 2 });
const fmt = (v, percent) => (v === null || v === undefined ? 'sin datos' : percent ? `${pf.format(v)} %` : nf.format(Math.round(v)));
const SEXES = [['both', 'Ambos sexos'], ['men', 'Hombres'], ['women', 'Mujeres']];
const DEFAULT_PROVINCE = '30';

// Display names: the data files keep the INE wording, and so does the CSV.
const NAT_LABELS = { 'Total Población': 'Población total', 'Total Extranjeros': 'Total extranjeros' };
const natLabel = (i) => NAT_LABELS[meta.nationalities[i]] ?? meta.nationalities[i];
// First nationality index of each group in meta.json.
const NAT_GROUPS = [['Totales', 0], ['Europa', 3], ['África', 15], ['América', 20], ['Asia y Oceanía', 33]];

const state = { year: 2021, view: 'sections' };
let meta;
let trends;

// ---------- theme ----------
const css = (name) => getComputedStyle(document.documentElement).getPropertyValue(name).trim();
const dark = window.matchMedia('(prefers-color-scheme: dark)');
// The same condition as the phone layout in style.css.
const phone = window.matchMedia('(max-width: 767px), (max-height: 500px)');
const canHover = window.matchMedia('(hover: hover)');
const axis = new Intl.NumberFormat('es-ES', { notation: 'compact' });
const POPUP = { maxWidth: 280, autoPanPaddingTopLeft: [12, 12], autoPanPaddingBottomRight: [64, 12] };
const REGIONS = { peninsula: [[35.8, -9.6], [43.9, 4.4]], canarias: [[27.6, -18.3], [29.5, -13.3]] };
const LAST_YEAR = () => meta.years[meta.years.length - 1];
const seqColors = () => [1, 2, 3, 4, 5].map((i) => css(`--seq-${i}`));
const seriesColors = () => [1, 2, 3, 4, 5, 6, 7, 8].map((i) => css(`--series-${i}`));

// Base map: IGN (Instituto Geográfico Nacional) open WMTS, CC BY 4.0. One layer for both themes;
// the dark theme inverts it in CSS (.basemap).
function tileLayer() {
  return L.tileLayer(
    'https://www.ign.es/wmts/ign-base?service=WMTS&request=GetTile&version=1.0.0&format=image/png' +
      '&layer=IGNBaseTodo&style=default&tilematrixset=GoogleMapsCompatible&tilematrix={z}&tilerow={y}&tilecol={x}',
    {
      className: 'basemap',
      maxZoom: 19,
      attribution: '<a href="https://www.scne.es/">IGN</a> CC BY 4.0 · Datos: <a href="https://www.ine.es/">INE</a>',
    },
  );
}

function makeMap(el) {
  const map = L.map(el, { preferCanvas: true, zoomSnap: 0.5, zoomControl: false });
  L.control.zoom({ position: 'topright', zoomInTitle: 'Acercar', zoomOutTitle: 'Alejar' }).addTo(map);
  map.attributionControl.setPrefix(false);
  map.setView([40.2, -3.7], 6);
  tileLayer().addTo(map);
  return map;
}

function legend(el, breaks, percent, title) {
  const colors = seqColors();
  if (!breaks.length) {
    el.innerHTML = '';
    return;
  }
  let lo = null;
  const rows = breaks.map((b, i) => {
    const from = lo === null ? null : lo;
    lo = b;
    // Classes are (from, to]: whole numbers start at the next one so that no value looks shared.
    const label = from === null ? `hasta ${fmt(b, percent)}` : percent ? `${pf.format(from)} – ${fmt(b, true)}` : from + 1 === b ? fmt(b) : `${fmt(from + 1)} – ${fmt(b)}`;
    return `<li><i style="background:${colors[colorSlot(i, breaks.length)]}"></i>${label}</li>`;
  });
  rows.push(`<li><i class="nodata"></i>sin datos</li>`);
  const open = el.querySelector('details') ? el.querySelector('details').open : !window.matchMedia('(max-height: 500px)').matches;
  el.innerHTML = `<details${open ? ' open' : ''}><summary>${title} · ${percent ? '% de la población' : 'personas'}</summary><ul>${rows.join('')}</ul></details>`;
}

// With fewer classes than colors, spread them over the ramp so the darkest still means "most".
const colorSlot = (i, n) => (n <= 1 ? 4 : Math.round((i * 4) / (n - 1)));
const fillFor = (value, breaks) => {
  const c = classOf(value, breaks);
  return c < 0 ? css('--nodata') : seqColors()[colorSlot(c, breaks.length)];
};

/**
 * Tells the user what a view is doing. The text goes to the filters panel; loading and
 * errors also go over the map or chart, because on a phone the panel is closed.
 * @param {'s'|'m'|'e'|'h'} view
 */
function notice(view, text, { busy = false, over = false, retry } = {}) {
  $(`${view}-status`).textContent = text;
  const box = $(`${view}-notice`);
  box.hidden = !(busy || over || retry);
  box.classList.toggle('busy', busy);
  box.setAttribute('role', retry ? 'alert' : 'status');
  box.textContent = box.hidden ? '' : text;
  if (retry) {
    const b = Object.assign(document.createElement('button'), { type: 'button', textContent: 'Reintentar' });
    b.addEventListener('click', retry);
    box.append(b);
  }
}
const OFFLINE = 'No se pudieron cargar los datos. Comprueba la conexión.';

/** Runs an export and shows its failure. Closing the share sheet does not count as one (see saveTextFile). */
async function exportFile(view, work) {
  try {
    await work();
  } catch {
    notice(view, 'No se pudo guardar el archivo.', { over: true });
  }
}

function fillSelects() {
  for (const sel of document.querySelectorAll('select.nat')) {
    sel.innerHTML = NAT_GROUPS.map(([name, from], g) => {
      const to = NAT_GROUPS[g + 1]?.[1] ?? meta.nationalities.length;
      const options = meta.nationalities.slice(from, to).map((n, i) => `<option value="${from + i}">${natLabel(from + i)}</option>`);
      return `<optgroup label="${name}">${options.join('')}</optgroup>`;
    }).join('');
    sel.value = '2'; // Total Extranjeros
  }
  for (const sel of document.querySelectorAll('select.sex')) {
    sel.innerHTML = SEXES.map(([v, l]) => `<option value="${v}">${l}</option>`).join('');
  }
  const provinceOptions = meta.provinces.map((p) => `<option value="${p.code}">${p.name}</option>`).join('');
  for (const id of ['s-province', 'm-province', 'h-province']) {
    $(id).innerHTML = provinceOptions;
    $(id).value = DEFAULT_PROVINCE;
  }
}

const municipalitiesOf = (province) =>
  Object.entries(meta.municipalities)
    .filter(([code]) => code.startsWith(province))
    .map(([code, name]) => ({ code, name }))
    .sort((a, b) => a.name.localeCompare(b.name, 'es'));

const yearIndex = () => meta.years.indexOf(state.year);

// ---------- view: sections ----------
const sections = { map: null, layer: null, picker: null, token: 0, boundsKey: '', selected: new Map(), shown: [], pop: null, index: null };

function sectionsControls() {
  return { province: $('s-province').value, nat: +$('s-nat').value, sex: $('s-sex').value, percent: $('s-percent').checked };
}

/** Changes the province. The KML selection belongs to one province, so it is emptied. */
function setProvince(province, municipalities = []) {
  if ($('s-province').value !== province || sections.province !== province) sections.selected.clear();
  sections.province = province;
  $('s-province').value = province;
  sections.picker.setItems(municipalitiesOf(province), municipalities);
}

function syncKml() {
  const n = sections.selected.size;
  const text = n ? `Descargar KML (${n})` : 'Descargar KML';
  $('s-kml').disabled = !n;
  $('s-kml').textContent = text;
  $('s-kml-map').hidden = !n;
  $('s-kml-map').textContent = text;
}

async function renderSections({ focus } = {}) {
  if (!sections.map) {
    sections.map = makeMap($('s-map'));
    const LocateControl = L.Control.extend({
      onAdd() {
        const b = L.DomUtil.create('button', 'leaflet-bar locate-button');
        Object.assign(b, { type: 'button', title: 'Mi ubicación', innerHTML: '<svg viewBox="0 0 24 24" aria-hidden="true"><circle cx="12" cy="12" r="6"/><path d="M12 2v4M12 18v4M2 12h4M18 12h4"/></svg>' });
        b.setAttribute('aria-label', 'Mi ubicación');
        L.DomEvent.on(b, 'click', (e) => { L.DomEvent.stop(e); locate(); });
        return b;
      },
    });
    new LocateControl({ position: 'topright' }).addTo(sections.map);
  }
  const token = ++sections.token;
  const c = sectionsControls();
  syncKml();
  syncSummary();
  $('s-csv').disabled = true; // until what is on the map matches the filters again
  notice('s', 'Cargando…', { busy: true });
  let fc;
  let pop;
  try {
    [fc, pop] = await Promise.all([loadSections(state.year, c.province), loadPopulation(state.year, c.province)]);
  } catch {
    if (token === sections.token) {
      // Never leave the old map under the new filters.
      sections.layer?.remove();
      sections.layer = null;
      $('s-legend').innerHTML = '';
      notice('s', OFFLINE, { retry: () => renderSections({ focus: true }) });
    }
    return;
  }
  if (token !== sections.token) return;
  const index = indexSections(pop);
  const chosen = new Set(sections.picker.selected);
  const features = chosen.size ? fc.features.filter((f) => chosen.has(f.properties.m)) : fc.features;
  const valueOf = (f) => {
    const row = index.get(f.properties.id);
    return c.percent ? rowPercent(pop, row, c.nat, c.sex) : rowValue(pop, row, c.nat, c.sex);
  };
  const values = features.map(valueOf);
  const breaks = quantileBreaks(values);
  Object.assign(sections, { pop, index, shown: features });

  if (sections.layer) sections.layer.remove();
  const outline = css('--outline');
  const selectedColor = css('--text-primary');
  // Read the colours once: a province has up to 4,400 sections.
  const colors = seqColors();
  const noData = css('--nodata');
  const fill = (v) => (classOf(v, breaks) < 0 ? noData : colors[colorSlot(classOf(v, breaks), breaks.length)]);
  sections.layer = L.geoJSON({ type: 'FeatureCollection', features }, {
    style: (f) => {
      const sel = sections.selected.has(f.properties.id);
      return { fillColor: fill(valueOf(f)), fillOpacity: 0.7, color: sel ? selectedColor : outline, weight: sel ? 3 : 0.6, opacity: sel ? 1 : 0.8 };
    },
    onEachFeature: (f, layer) => {
      if (canHover.matches) layer.bindTooltip(() => `${f.properties.n}<br><b>${fmt(valueOf(f), c.percent)}</b>`, { sticky: true });
      layer.bindPopup(() => sectionPopup(f, c), POPUP);
    },
  }).addTo(sections.map);
  sections.layer.on('click', () => hapticTap());

  const key = `${state.year}|${c.province}|${[...chosen].sort()}`;
  if (features.length && (focus || key.split('|').slice(1).join('|') !== sections.boundsKey)) {
    sections.map.fitBounds(sections.layer.getBounds(), { padding: [16, 16] });
  }
  sections.boundsKey = key.split('|').slice(1).join('|');
  legend($('s-legend'), breaks, c.percent, natLabel(c.nat));
  const missing = chosen.size && !features.length;
  notice('s', missing ? `Sin secciones para esos municipios en ${state.year}.` : `${nf.format(features.length)} secciones · ${state.year}`, { over: missing });
  $('s-csv').disabled = !features.length;
}

function sectionRows(f, c) {
  const row = sections.index.get(f.properties.id);
  const pop = sections.pop;
  const nat = natLabel(c.nat);
  const rows = [
    ['Municipio', f.properties.n],
    ['Sección censal', f.properties.id],
    ['Año', String(state.year)],
    ['Nacionalidad', nat],
    ['Total', fmt(rowValue(pop, row, c.nat, 'both'))],
    ['Hombres', fmt(rowValue(pop, row, c.nat, 'men'))],
    ['Mujeres', fmt(rowValue(pop, row, c.nat, 'women'))],
  ];
  if (c.nat !== TOTAL) rows.push(['% de la población', fmt(rowPercent(pop, row, c.nat, 'both'), true)]);
  return rows;
}

function sectionPopup(f, c) {
  const el = document.createElement('div');
  el.className = 'popup';
  const id = f.properties.id;
  el.innerHTML = `<table>${sectionRows(f, c).filter(([k]) => k !== 'Año').map(([k, v]) => `<tr><th>${k}</th><td>${v}</td></tr>`).join('')}</table>`;
  const b = document.createElement('button');
  b.type = 'button';
  b.textContent = sections.selected.has(id) ? 'Quitar de la descarga KML' : 'Añadir a la descarga KML';
  b.addEventListener('click', () => {
    if (sections.selected.has(id)) sections.selected.delete(id);
    else sections.selected.set(id, f);
    sections.map.closePopup();
    sections.layer.resetStyle();
    syncKml();
  });
  el.append(b);
  return el;
}

async function downloadKml() {
  const c = sectionsControls();
  const items = [...sections.selected.values()].map((f) => ({
    feature: f,
    title: `${f.properties.n} · ${f.properties.id}`,
    rows: sectionRows(f, c),
  }));
  await saveTextFile(`secciones-${state.year}.kml`, buildKml(`Mapa de Nacionalidades ${state.year}`, items), 'application/vnd.google-earth.kml+xml');
}

const csvCell = (v) => (typeof v === 'string' && /[",;\n]/.test(v) ? `"${v.replace(/"/g, '""')}"` : v ?? '');
const toCsv = (rows) => rows.map((r) => r.map(csvCell).join(',')).join('\n') + '\n';

async function downloadSectionsCsv() {
  const c = sectionsControls();
  const { pop, index } = sections;
  const nat = meta.nationalities[c.nat];
  const rows = [['seccion_censal', 'municipio_codigo', 'municipio', 'anio', 'nacionalidad', 'hombres', 'mujeres', 'total', 'total_poblacion']];
  for (const f of sections.shown) {
    const r = index.get(f.properties.id);
    rows.push([f.properties.id, f.properties.m, f.properties.n, state.year, nat,
      rowValue(pop, r, c.nat, 'men'), rowValue(pop, r, c.nat, 'women'), rowValue(pop, r, c.nat), rowValue(pop, r, TOTAL)]);
  }
  await saveTextFile(`secciones-${c.province}-${state.year}.csv`, toCsv(rows), 'text/csv');
}

async function locate() {
  notice('s', 'Buscando tu ubicación…', { busy: true });
  let pos;
  try {
    pos = await currentPosition();
  } catch (e) {
    const denied = e.message === 'permission';
    notice('s', denied ? 'Sin permiso de ubicación. Actívalo en los ajustes del dispositivo.' : 'No se pudo obtener la ubicación.', denied ? { over: true } : { retry: locate });
    return;
  }
  let p;
  let s;
  try {
    p = findFeature((await loadProvinces()).features, pos.lng, pos.lat);
    if (p) s = findFeature((await loadSections(state.year, p.properties.p)).features, pos.lng, pos.lat);
  } catch {
    notice('s', OFFLINE, { retry: locate });
    return;
  }
  if (!p) {
    notice('s', 'Tu ubicación está fuera de España.', { over: true });
    return;
  }
  setProvince(p.properties.p, s ? [s.properties.m] : []);
  await renderSections({ focus: true });
  sections.here?.remove();
  sections.here = L.circleMarker([pos.lat, pos.lng], { radius: 7, color: '#fff', weight: 2, fillColor: css('--series-2'), fillOpacity: 1 })
    .bindTooltip('Estás aquí')
    .addTo(sections.map);
  if (s) {
    sections.map.setView([pos.lat, pos.lng], 15);
    sections.layer.eachLayer((l) => l.feature.properties.id === s.properties.id && l.openPopup([pos.lat, pos.lng]));
  }
}

// ---------- view: municipalities ----------
const munis = { chart: null, token: 0, rows: [] };

async function renderMunicipalities() {
  const token = ++munis.token;
  const province = $('m-province').value;
  const nat = +$('m-nat').value;
  const sex = $('m-sex').value;
  const percent = $('m-percent').checked;
  $('m-csv').disabled = true;
  notice('m', 'Cargando…', { busy: true });
  let pop;
  try {
    pop = await loadPopulation(state.year, province);
  } catch {
    if (token === munis.token) {
      munis.chart?.destroy();
      munis.chart = null;
      munis.rows = [];
      notice('m', OFFLINE, { retry: renderMunicipalities });
    }
    return;
  }
  if (token !== munis.token) return;
  const agg = byMunicipality(pop, nat);
  let rows = [...agg.entries()].map(([code, a]) => ({ code, name: meta.municipalities[code] ?? code, a, v: measure(a, sex, percent) }));
  rows.sort($('m-sort').checked ? (x, y) => (y.v ?? -1) - (x.v ?? -1) : (x, y) => x.name.localeCompare(y.name, 'es'));
  munis.rows = rows;

  const colors = seriesColors();
  const stacked = sex === 'both' && !percent;
  const datasets = stacked
    ? [
        { label: 'Hombres', data: rows.map((r) => r.a.m), backgroundColor: colors[0] },
        { label: 'Mujeres', data: rows.map((r) => r.a.w), backgroundColor: colors[1] },
      ]
    : [{ label: percent ? '% de la población' : 'Personas', data: rows.map((r) => r.v), backgroundColor: colors[0] }];
  const height = Math.max(320, rows.length * 24 + 60);
  $('m-wrap').style.height = `${height}px`;
  if (munis.chart) munis.chart.destroy();
  munis.chart = new Chart($('m-chart'), {
    type: 'bar',
    data: { labels: rows.map((r) => shorten(r.name)), datasets },
    plugins: [endLabels(rows.map((r) => fmt(r.v, percent)))],
    options: chartOptions({
      pixelRatio: safePixelRatio($('m-wrap').clientWidth, height),
      title: (items) => rows[items[0].dataIndex].name,
      indexAxis: 'y',
      stacked,
      percent,
      legend: stacked,
      tooltip: (ctx) => `${ctx.dataset.label}: ${fmt(ctx.parsed.x, percent)}`,
    }),
  });
  const name = meta.provinces.find((p) => p.code === province)?.name;
  $('m-chart').setAttribute('aria-label', `${natLabel(nat)} por municipio, ${name}, ${state.year}. Los datos están en la descarga CSV.`);
  $('m-csv').disabled = false;
  notice('m', `${name} · ${nf.format(rows.length)} municipios · ${state.year}`);
}

// Long names would leave no room for the bars on a phone; the tooltip has the full name.
const shorten = (name) => (phone.matches && name.length > 20 ? `${name.slice(0, 19).trim()}…` : name);

// iOS refuses canvases over 16.7 million pixels, and Burgos has 371 rows.
const safePixelRatio = (w, h) => Math.min(window.devicePixelRatio || 1, Math.sqrt(16e6 / Math.max(1, w * h)));

/** Writes each value at the end of its bar, so nobody needs the tooltip to read it. */
const endLabels = (texts) => ({
  id: 'endLabels',
  afterDatasetsDraw({ ctx, _metasets: metas }) {
    ctx.save();
    ctx.font = '11px system-ui, sans-serif';
    ctx.fillStyle = css('--text-secondary');
    ctx.textBaseline = 'middle';
    metas[metas.length - 1].data.forEach((bar, i) => ctx.fillText(texts[i], bar.x + 6, bar.y));
    ctx.restore();
  },
});

function chartOptions({ indexAxis = 'x', stacked = false, percent, legend: showLegend, tooltip, title, pixelRatio }) {
  const text = css('--text-secondary');
  const grid = css('--grid');
  const valueAxis = indexAxis === 'y' ? 'x' : 'y';
  const scales = {
    [valueAxis]: {
      stacked,
      // The bar chart scrolls, so its scale goes on top, where it is seen first.
      position: indexAxis === 'y' ? 'top' : 'left',
      beginAtZero: true,
      grid: { color: grid },
      ticks: { color: text, maxRotation: 0, maxTicksLimit: phone.matches ? 5 : 9, callback: (v) => (percent ? `${nf.format(v)} %` : axis.format(v)) },
    },
    [indexAxis === 'y' ? 'y' : 'x']: { stacked, grid: { display: false }, ticks: { color: text, autoSkip: indexAxis !== 'y', maxRotation: 0 } },
  };
  return {
    indexAxis,
    maintainAspectRatio: false,
    animation: false,
    ...(pixelRatio && { devicePixelRatio: pixelRatio }),
    // Without the axis, a horizontal chart looks for the nearest bar left to right.
    interaction: { mode: 'index', intersect: false, axis: indexAxis === 'y' ? 'y' : 'x' },
    layout: { padding: { right: indexAxis === 'y' ? 56 : 8 } },
    scales,
    elements: { bar: { borderRadius: 4, borderSkipped: 'start' }, line: { borderWidth: 2 }, point: { radius: 4, hoverRadius: 6 } },
    datasets: { bar: { barPercentage: 0.8, categoryPercentage: 0.85 } },
    plugins: {
      legend: { display: showLegend, labels: { color: text, usePointStyle: true } },
      tooltip: { callbacks: { label: tooltip, ...(title && { title }) } },
    },
  };
}

async function downloadMunicipalitiesCsv() {
  const nat = meta.nationalities[+$('m-nat').value];
  const rows = [['municipio_codigo', 'municipio', 'anio', 'nacionalidad', 'hombres', 'mujeres', 'total', 'total_poblacion']];
  for (const r of munis.rows) rows.push([r.code, r.name, state.year, nat, r.a.m, r.a.w, r.a.m + r.a.w, r.a.totalM + r.a.totalW]);
  await saveTextFile(`municipios-${$('m-province').value}-${state.year}.csv`, toCsv(rows), 'text/csv');
}

// ---------- view: Spain ----------
const spain = { map: null, layer: null, fitted: false };

async function renderSpain() {
  if (!spain.map) spain.map = makeMap($('e-map'));
  let provinces;
  notice('e', 'Cargando…', { busy: true });
  try {
    provinces = await loadProvinces();
  } catch {
    notice('e', OFFLINE, { retry: renderSpain });
    return;
  }
  notice('e', '');
  const nat = +$('e-nat').value;
  const sex = $('e-sex').value;
  const percent = $('e-percent').checked;
  const year = trends.provinces[yearIndex()];
  const valueOf = (f) => measure(provinceAggregate(year, f.properties.p, nat), sex, percent);
  const breaks = quantileBreaks(provinces.features.map(valueOf));
  const names = new Map(meta.provinces.map((p) => [p.code, p.name]));
  if (spain.layer) spain.layer.remove();
  spain.layer = L.geoJSON(provinces, {
    style: (f) => ({ fillColor: fillFor(valueOf(f), breaks), fillOpacity: 0.75, color: css('--outline'), weight: 1 }),
    onEachFeature: (f, layer) => {
      const open = () => {
        setProvince(f.properties.p);
        $('s-nat').value = String(nat);
        $('s-sex').value = sex;
        $('s-percent').checked = percent;
        show('sections');
      };
      if (canHover.matches) {
        layer.bindTooltip(() => `${names.get(f.properties.p)}<br><b>${fmt(valueOf(f), percent)}</b>`, { sticky: true });
        layer.on('click', open);
        return;
      }
      // A finger has no hover: the first tap shows the figure and offers the jump.
      layer.bindPopup(() => {
        const el = document.createElement('div');
        el.className = 'popup';
        el.innerHTML = `<p>${names.get(f.properties.p)} · ${state.year}<br><b>${fmt(valueOf(f), percent)}</b> <small>${natLabel(nat)}</small></p>`;
        const b = Object.assign(document.createElement('button'), { type: 'button', textContent: 'Ver secciones censales' });
        b.addEventListener('click', open);
        el.append(b);
        return el;
      }, POPUP);
    },
  }).addTo(spain.map);
  if (!spain.fitted) {
    spain.map.fitBounds(REGIONS.peninsula);
    spain.fitted = true;
  }
  legend($('e-legend'), breaks, percent, natLabel(nat));
  const total = measure(nationalAggregate(year, nat), sex, percent);
  $('e-total').innerHTML = `España, ${state.year}<br><b>${fmt(total, percent)}</b><br><small>${natLabel(nat)}${percent ? '' : ' · personas'}</small>`;
}

// ---------- view: history ----------
const hist = { chart: null, token: 0, provincePicker: null, muniPicker: null, colorOf: new Map() };

function colorFor(key, active) {
  // Colour follows the entity: a series keeps its colour while it stays selected.
  for (const k of [...hist.colorOf.keys()]) if (!active.includes(k)) hist.colorOf.delete(k);
  if (!hist.colorOf.has(key)) {
    const used = new Set(hist.colorOf.values());
    hist.colorOf.set(key, [0, 1, 2, 3, 4, 5, 6, 7].find((i) => !used.has(i)) ?? 0);
  }
  return seriesColors()[hist.colorOf.get(key)];
}

async function renderHistory() {
  const token = ++hist.token;
  const level = document.querySelector('input[name="h-level"]:checked').value;
  const nat = +$('h-nat').value;
  const sex = $('h-sex').value;
  const percent = $('h-percent').checked;
  $('h-provinces-field').hidden = level !== 'province';
  $('h-province-field').hidden = level !== 'municipality';
  $('h-municipalities-field').hidden = level !== 'municipality';

  let series = [];
  if (level === 'national') {
    series = [{ key: 'ES', name: 'España', values: trends.provinces.map((y) => measure(nationalAggregate(y, nat), sex, percent)) }];
  } else if (level === 'province') {
    const names = new Map(meta.provinces.map((p) => [p.code, p.name]));
    series = hist.provincePicker.selected.map((code) => ({
      key: code,
      name: names.get(code),
      values: trends.provinces.map((y) => measure(provinceAggregate(y, code, nat), sex, percent)),
    }));
  } else {
    const province = $('h-province').value;
    const chosen = hist.muniPicker.selected;
    if (chosen.length) {
      notice('h', 'Cargando…', { busy: true });
      let pops;
      try {
        pops = await Promise.all(meta.years.map((y) => loadPopulation(y, province)));
      } catch {
        if (token === hist.token) notice('h', OFFLINE, { retry: renderHistory });
        return;
      }
      if (token !== hist.token) return;
      const perYear = pops.map((p) => byMunicipality(p, nat));
      series = chosen.map((code) => ({ key: code, name: meta.municipalities[code], values: perYear.map((m) => measure(m.get(code), sex, percent)) }));
    }
  }
  if (token !== hist.token) return;
  const active = series.map((s) => s.key);
  if (hist.chart) hist.chart.destroy();
  hist.chart = new Chart($('h-chart'), {
    type: 'line',
    data: {
      labels: meta.years.map(String),
      datasets: series.map((s) => {
        const color = colorFor(s.key, active);
        return { label: s.name, data: s.values, borderColor: color, backgroundColor: color, spanGaps: false };
      }),
    },
    options: chartOptions({ percent, legend: series.length > 1, tooltip: (ctx) => `${ctx.dataset.label}: ${fmt(ctx.parsed.y, percent)}` }),
  });
  const nationalityNote = meta.nationalities[nat].includes('Europa') || nat === 3
    ? ' · 2021: el Reino Unido pasa de la UE a «Resto de Europa»'
    : '';
  $('h-chart').setAttribute('aria-label', `Evolución de ${natLabel(nat)}, ${meta.years[0]} a ${LAST_YEAR()}: ${series.map((s) => s.name).join(', ')}`);
  if (series.length) notice('h', `${natLabel(nat)}${nationalityNote}`);
  else notice('h', level === 'province' ? 'Elige al menos una provincia en los filtros.' : 'Elige al menos un municipio en los filtros.', { over: true });
}

// ---------- filters: a side panel on wide screens, a bottom sheet on phones ----------
const sheets = {};
const plural = (codes, names, many) => (codes.length === 1 ? names(codes[0]) : `${codes.length} ${many}`);
const provinceName = (code) => meta.provinces.find((p) => p.code === code)?.name ?? '';

/** What the closed filters say: [place, detail, how many filters are not the default]. */
function summary(view) {
  const p = { sections: 's', municipalities: 'm', spain: 'e', history: 'h' }[view];
  const sex = $(`${p}-sex`).value;
  const percent = $(`${p}-percent`).checked;
  const extra = [sex !== 'both' && SEXES.find(([v]) => v === sex)[1], percent && '% de la población'].filter(Boolean);
  let place = 'España';
  const count = extra.length + (+$(`${p}-nat`).value !== 2);
  if (view === 'sections') {
    const chosen = sections.picker.selected;
    place = chosen.length ? plural(chosen, (c) => meta.municipalities[c], 'municipios') : `${provinceName($('s-province').value)} (provincia)`;
  } else if (view === 'spain') {
    // The national figure is the headline of this view, so it stays visible with the filters closed.
    place = `España: ${fmt(measure(nationalAggregate(trends.provinces[yearIndex()], +$('e-nat').value), sex, percent), percent)}`;
  } else if (view === 'municipalities') place = `Municipios de ${provinceName($('m-province').value)}`;
  else if (view === 'history') {
    const level = document.querySelector('input[name="h-level"]:checked').value;
    if (level === 'province') place = plural(hist.provincePicker.selected, provinceName, 'provincias');
    if (level === 'municipality') place = plural(hist.muniPicker.selected, (c) => meta.municipalities[c], 'municipios');
  }
  const when = view === 'history' ? `${meta.years[0]}-${LAST_YEAR()}` : state.year;
  return [place, [natLabel(+$(`${p}-nat`).value), ...extra, when].join(' · '), count];
}

function syncSummary() {
  const sheet = sheets[state.view];
  if (!sheet) return;
  const [place, detail, count] = summary(state.view);
  sheet.bar.querySelector('b').textContent = place;
  sheet.bar.querySelector('small').textContent = detail;
  const badge = sheet.bar.querySelector('i');
  badge.textContent = count || '';
  badge.hidden = !count;
  sheet.bar.setAttribute('aria-label', `Filtros: ${place}, ${detail}`);
}

function toggleSheet(view, open, { focus = true } = {}) {
  const sheet = sheets[view];
  if (!sheet || sheet.aside.classList.contains('open') === open) return;
  sheet.aside.classList.toggle('open', open);
  sheet.scrim.classList.toggle('open', open);
  sheet.bar.setAttribute('aria-expanded', String(open));
  // Behind an open sheet nothing takes focus (ignored by browsers without inert).
  for (const el of [document.querySelector('.top'), document.querySelector('.tabs'), sheet.bar, sheet.stage]) el.inert = open;
  if (!focus) return; // closed by a change of view or layout, not by the user
  (open ? sheet.done : sheet.bar).focus({ preventScroll: true });
  hapticTap();
}

/** Closes the open sheet, if any. Returns whether there was one. */
function closeSheet(options) {
  if (!sheets[state.view]?.aside.classList.contains('open')) return false;
  toggleSheet(state.view, false, options);
  return true;
}

function buildSheets() {
  for (const aside of document.querySelectorAll('.controls')) {
    const section = aside.parentElement;
    const view = section.id.slice('view-'.length);
    aside.id = `${view}-filters`;
    const head = document.createElement('div');
    head.className = 'sheet-head';
    head.innerHTML = '<h2>Filtros</h2><button type="button">Listo</button>';
    aside.prepend(head);
    const bar = Object.assign(document.createElement('button'), { type: 'button', className: 'sumbar' });
    bar.setAttribute('aria-expanded', 'false');
    bar.setAttribute('aria-controls', aside.id);
    bar.innerHTML = '<span class="what"><b></b><small></small></span><span class="open">Filtros<i hidden></i><svg viewBox="0 0 24 24" aria-hidden="true"><path d="M5 15l7-7 7 7"/></svg></span>';
    const scrim = document.createElement('div');
    scrim.className = 'scrim';
    section.append(bar, scrim);
    const done = head.querySelector('button');
    sheets[view] = { aside, bar, scrim, done, stage: section.querySelector('.stage') };
    bar.addEventListener('click', () => toggleSheet(view, true));
    done.addEventListener('click', () => toggleSheet(view, false));
    scrim.addEventListener('click', () => toggleSheet(view, false));
    aside.addEventListener('change', syncSummary);
    aside.addEventListener('click', () => syncSummary());
  }
  document.addEventListener('keydown', (e) => e.key === 'Escape' && closeSheet());
  // Turning a tablet can switch to the side panel: nothing may stay blocked.
  phone.addListener(() => {
    closeSheet({ focus: false });
    renderers[state.view]();
  });
}

// ---------- navigation ----------
const renderers = { sections: renderSections, municipalities: renderMunicipalities, spain: renderSpain, history: renderHistory, about: () => {} };

function setYear(year) {
  state.year = year;
  $('year').value = String(year);
  $('yearPrev').disabled = year === meta.years[0];
  $('yearNext').disabled = year === LAST_YEAR();
  syncSummary();
}

function show(view) {
  closeSheet({ focus: false });
  state.view = view;
  for (const b of document.querySelectorAll('.tabs button')) {
    if (b.dataset.view === view) b.setAttribute('aria-current', 'page');
    else b.removeAttribute('aria-current');
  }
  // Evolución shows every year and Fuentes none.
  $('yearBox').hidden = view === 'history' || view === 'about';
  for (const v of document.querySelectorAll('.view')) v.hidden = v.id !== `view-${view}`;
  window.history.replaceState(null, '', `#${view}`);
  // Before drawing: a map that was hidden still has its old size, and would be fitted to it.
  sections.map?.invalidateSize();
  spain.map?.invalidateSize();
  syncSummary();
  return renderers[view]();
}

/** Android's back button: closes the filters, then returns to the first view, then leaves. */
function goBack() {
  if (closeSheet()) return;
  if (state.view !== 'sections') show('sections');
  else exitApp();
}

// Routes from outside the web app: iOS App Intents and Spotlight.
let ready = false;

/** Opens a route: 'sections/p=28', 'locate', or the name of a view. Ignores anything else. */
async function applyNativeRoute(route) {
  const province = /^sections\/p=(\d{2})$/.exec(route)?.[1];
  if (province) {
    if (!provinceName(province)) return;
    setProvince(province);
    sections.boundsKey = ''; // fit the map to the province even if it was already the chosen one
    show('sections');
  } else if (route === 'locate') {
    // One after the other: the end of the drawing would erase what locate() says.
    await show('sections');
    if (state.view === 'sections') await locate();
  } else if (['spain', 'history', 'municipalities', 'about'].includes(route)) show(route);
}

window.addEventListener('mapa:route', (e) => {
  // Until the data loads, keep it for the end of init().
  window.__pendingMapaRoute = ready ? null : e.detail;
  if (ready) applyNativeRoute(e.detail);
});

async function init() {
  window.__appReady = true; // the bundle runs: index.html must not show its "too old" banner
  onBackButton(goBack); // before the data loads, so that back also works if that fails
  [meta, trends] = await Promise.all([loadMeta(), loadTrends()]);
  $('version').textContent = pkg.version;
  $('year').innerHTML = meta.years.map((y) => `<option>${y}</option>`).join('');
  fillSelects();
  buildSheets();

  sections.picker = new Picker($('s-municipalities'), { placeholder: 'Buscar municipio…', onChange: () => renderSections() });
  setProvince(DEFAULT_PROVINCE, ['30030']);
  hist.provincePicker = new Picker($('h-provinces'), { max: 8, placeholder: 'Buscar provincia…', onChange: () => renderHistory() });
  hist.provincePicker.setItems(meta.provinces.map((p) => ({ code: p.code, name: p.name })), ['28', '08', DEFAULT_PROVINCE]);
  hist.muniPicker = new Picker($('h-municipalities'), { max: 8, placeholder: 'Buscar municipio…', onChange: () => renderHistory() });
  hist.muniPicker.setItems(municipalitiesOf(DEFAULT_PROVINCE), ['30030']);

  setYear(state.year);
  const goToYear = (year) => {
    setYear(year);
    renderers[state.view]();
  };
  $('year').addEventListener('change', () => goToYear(+$('year').value));
  for (const [id, step] of [['yearPrev', -1], ['yearNext', 1]]) {
    $(id).addEventListener('click', () => {
      hapticTap();
      goToYear(state.year + step);
    });
  }
  $('s-province').addEventListener('change', () => {
    setProvince($('s-province').value);
    renderSections({ focus: true });
  });
  for (const id of ['s-nat', 's-sex', 's-percent']) $(id).addEventListener('change', () => renderSections());
  for (const id of ['s-kml', 's-kml-map']) $(id).addEventListener('click', () => exportFile('s', downloadKml));
  $('s-csv').addEventListener('click', () => exportFile('s', downloadSectionsCsv));
  $('s-locate').addEventListener('click', locate);
  $('e-region').addEventListener('click', () => {
    const toCanarias = $('e-region').textContent === 'Ver Canarias';
    spain.map.fitBounds(toCanarias ? REGIONS.canarias : REGIONS.peninsula);
    $('e-region').textContent = toCanarias ? 'Ver Península y Baleares' : 'Ver Canarias';
  });
  for (const id of ['m-province', 'm-nat', 'm-sex', 'm-percent', 'm-sort']) $(id).addEventListener('change', renderMunicipalities);
  $('m-csv').addEventListener('click', () => exportFile('m', downloadMunicipalitiesCsv));
  for (const id of ['e-nat', 'e-sex', 'e-percent']) $(id).addEventListener('change', renderSpain);
  for (const id of ['h-nat', 'h-sex', 'h-percent']) $(id).addEventListener('change', renderHistory);
  for (const r of document.querySelectorAll('input[name="h-level"]')) r.addEventListener('change', renderHistory);
  $('h-province').addEventListener('change', () => {
    hist.muniPicker.setItems(municipalitiesOf($('h-province').value));
    renderHistory();
  });
  for (const b of document.querySelectorAll('.tabs button')) {
    b.addEventListener('click', () => {
      hapticTap();
      show(b.dataset.view);
    });
  }

  dark.addListener(() => renderers[state.view]());

  const fromHash = location.hash.slice(1);
  show(renderers[fromHash] ? fromHash : 'sections');

  ready = true;
  if (window.__pendingMapaRoute) {
    const route = window.__pendingMapaRoute;
    window.__pendingMapaRoute = null;
    applyNativeRoute(route);
  }
}

init().catch(() => {
  const main = document.querySelector('main');
  main.innerHTML = '<div class="notice" role="alert">No se pudo iniciar la aplicación. Comprueba la conexión.<button type="button">Reintentar</button></div>';
  main.querySelector('button').addEventListener('click', () => location.reload());
});
