// This file builds the map: layers, popups, layer menu, legends, label toggle, and hover outline.


// ---- settings ----
const BASEMAP = 'https://basemaps.cartocdn.com/gl/positron-gl-style/style.json';   // light gray basemap (CARTO Positron)

const TIER_COLORS = ['match', ['get', 'tier'],                                       // underserved tracts by tier
  'Banking Desert', '#2E4A66',                                                       // slate
  'AFS Majority',   '#C0583A',                                                       // terracotta
  '#999999'];                                                                        // fallback (shouldn't happen)

const SCORE_COLORS = ['match', ['coalesce', ['get', 'score_class'], ''],             // priority classes
  'Low',       '#EBD9E8',
  'Moderate',  '#C29BBE',
  'High',      '#8E5A8B',
  'Very High', '#4A1F4F',
  '#999999'];


// ---- popup helpers ----
const fmt  = n => Number(n).toLocaleString('en-US');                                // 12345 -> "12,345"
const note = txt => `<span class="pop-note">${txt}</span>`;                         // small gray text
const pct  = v => (v == null) ? '—' : `${Number(v).toFixed(1)}%`;                   // 12.34 -> "12.3%" (null -> dash)

// one table row: label on the left, value on the right, metro average in gray if given
function row(label, value, metroVal) {
  const m = (metroVal == null) ? '' : note(` (metro avg ${Math.round(metroVal)}%)`);
  return `<tr><td class="pop-label">${label}</td><td class="pop-value">${value}${m}</td></tr>`;
}

// section header, e.g. DEMOGRAPHICS
const hdr = txt => `<tr><td colspan="2" class="pop-hdr">${txt}</td></tr>`;

// build the popup for one tract (p = the tract's fields from tracts.geojson)
function popupHTML(p, metro) {
  // nearest bank: distance, plus walk/drive minutes or "straight-line"
  const how = (p.dist_mode === 'straight')
    ? ' straight-line'
    : ` &middot; ${p.trip_min} min ${p.dist_mode}`;
  const nearest = `${fmt(p.dist_m)} m${note(how)}`;

  const status = p.tier + (Number(p.near) === 1 ? note(' (near threshold)') : '');
  const score  = (p.score == null) ? '—' : `${p.score_class} (${Number(p.score).toFixed(2)})`;   // e.g. "High (0.62)"
  const income = (p.med_income == null) ? '—'
    : `$${fmt(p.med_income)}${note(` (metro $${fmt(metro.income)})`)}`;

  return '<div class="pop">' +
    `<div class="pop-county">${p.county ?? ''}</div>` +
    `<div class="pop-tract">Tract ${p.GEOID}</div>` +
    '<table class="pop-table">' +

    hdr('Access') +
    row('Status', status) +
    row('Area Type', p.area_type) +
    row('Nearest Bank or Credit Union', nearest) +
    row('Banks &amp; Credit Unions Nearby', `${p.banks_near}${note(' ' + p.count_scope)}`) +
    row('Pawnshops &amp; Check Cashers Nearby', `${p.afs_near}${note(' ' + p.count_scope)}`) +

    hdr('Priority') +
    row('Score', score) +

    hdr('Demographics') +
    row('Population', fmt(p.total_population)) +
    row('Median Income', income) +
    row('Car-free Households', pct(p.pct_no_vehicle),      metro.car_free) +
    row('Poverty',             pct(p.poverty_pct),         metro.poverty_pct) +
    row('Bachelor&rsquo;s+',   pct(p.bach_or_higher_pct),  metro.bach_or_higher_pct) +
    row('Black',               pct(p.black_pct),           metro.black_pct) +
    row('Hispanic',            pct(p.hispanic_pct),        metro.hispanic_pct) +
    row('Asian',               pct(p.asian_pct),           metro.asian_pct) +
    row('Foreign-born',        pct(p.foreign_born_pct),    metro.foreign_born_pct) +
    row('Renters',             pct(p.renter_pct),          metro.renter_pct) +
    row('Transit Commuters',   pct(p.public_transit_pct),  metro.public_transit_pct) +

    '</table></div>';
}


// ---- place an HTML element from index.html on the map as a control ----
const asControl = el => ({ onAdd: () => el, onRemove: () => el.remove() });


async function main() {

  // metro comparison values and the starting view (from R)
  const metro = await fetch('data/metro.json').then(r => {
    if (!r.ok) throw new Error(`data/metro.json: ${r.status}`);
    return r.json();
  });

  const map = new maplibregl.Map({
    container: 'map',
    style: BASEMAP,
    bounds: metro.nyc_bounds,                                                        // start zoomed to the five boroughs
    minZoom: 7,                                                                      // don't let people zoom out too far
    attributionControl: { compact: true }                                            // map credits behind an (i) button
  });

  // panels from index.html, placed in the map corners
  map.addControl(asControl(document.getElementById('layer-panel')),   'top-left');
  map.addControl(asControl(document.getElementById('info-card')),     'top-right');
  map.addControl(asControl(document.getElementById('label-control')), 'top-right');
  map.addControl(asControl(document.getElementById('legends')),       'bottom-left');


  map.on('load', () => {
    // ---- collapse map credits into the (i) button ----
    const attrib = document.querySelector('.maplibregl-ctrl-attrib');
    if (attrib) { attrib.classList.remove('maplibregl-compact-show'); attrib.removeAttribute('open'); }


    // ---- basemap place names: hidden at the start (label button switches them) ----
    const labelIds = map.getStyle().layers.filter(l => l.type === 'symbol').map(l => l.id);
    labelIds.forEach(id => map.setLayoutProperty(id, 'visibility', 'none'));


    // ---- data ----
    map.addSource('tracts', { type: 'geojson', data: 'data/tracts.geojson', promoteId: 'GEOID' });  // GEOID = feature id (for hover)
    map.addSource('banks',  { type: 'geojson', data: 'data/banks.geojson' });
    map.addSource('afs',    { type: 'geojson', data: 'data/afs.geojson' });
    map.addSource('cbsa',   { type: 'geojson', data: 'data/cbsa.geojson' });
    map.addSource('mask',   { type: 'geojson', data: 'data/mask.geojson' });

    const underserved = ['!=', ['get', 'tier'], 'Served'];                          // banking deserts + AFS majority


    // ---- layers (drawn bottom to top) ----
    // outside the study area: fade + dashed CBSA outline
    map.addLayer({ id: 'mask', type: 'fill', source: 'mask',
      paint: { 'fill-color': '#FFFFFF', 'fill-opacity': 0.5 } });
    map.addLayer({ id: 'cbsa-outline', type: 'line', source: 'cbsa',
      paint: { 'line-color': '#666666', 'line-width': 1, 'line-dasharray': [2, 2] } });

    // served tracts: light gray
    map.addLayer({ id: 'served', type: 'fill', source: 'tracts',
      filter: ['==', ['get', 'tier'], 'Served'],
      paint: { 'fill-color': '#E6E6E6', 'fill-opacity': 0.5 } });

    // underserved tracts colored by tier (on at start)
    map.addLayer({ id: 'underserved', type: 'fill', source: 'tracts', filter: underserved,
      paint: { 'fill-color': TIER_COLORS, 'fill-opacity': 0.8 } });

    // underserved tracts colored by priority class (off at start)
    map.addLayer({ id: 'priority', type: 'fill', source: 'tracts', filter: underserved,
      layout: { visibility: 'none' },
      paint: { 'fill-color': SCORE_COLORS, 'fill-opacity': 0.85 } });

    // black outline around the top 10% of each tier
    map.addLayer({ id: 'top10', type: 'line', source: 'tracts',
      filter: ['==', ['to-number', ['get', 'top10']], 1],
      paint: { 'line-color': '#111111', 'line-width': 1.5 } });

    // invisible layer over every tract: handles clicks and hover, whichever layers are on
    map.addLayer({ id: 'tracts-hit', type: 'fill', source: 'tracts',
      paint: { 'fill-color': '#000000', 'fill-opacity': 0 } });

    // gray outline on the tract under the cursor
    map.addLayer({ id: 'hover-line', type: 'line', source: 'tracts',
      paint: { 'line-color': '#666666', 'line-width': 1.2,
               'line-opacity': ['case', ['boolean', ['feature-state', 'hover'], false], 1, 0] } });

    // points (off at start)
    map.addLayer({ id: 'banks', type: 'circle', source: 'banks', layout: { visibility: 'none' },
      paint: { 'circle-color': '#2E4A66', 'circle-radius': 2.5,
               'circle-stroke-color': '#FFFFFF', 'circle-stroke-width': 0.5 } });
    map.addLayer({ id: 'afs', type: 'circle', source: 'afs', layout: { visibility: 'none' },
      paint: { 'circle-color': '#C0583A', 'circle-radius': 2.5,
               'circle-stroke-color': '#FFFFFF', 'circle-stroke-width': 0.5 } });


    // ---- popups ----
    map.on('click', 'tracts-hit', e => {
      new maplibregl.Popup({ maxWidth: 'none' })
        .setLngLat(e.lngLat)
        .setHTML(popupHTML(e.features[0].properties, metro))
        .addTo(map);
    });


    // ---- hover outline ----
    let hoverId = null;
    const setHover = id => {
      if (hoverId !== null) map.setFeatureState({ source: 'tracts', id: hoverId }, { hover: false });
      hoverId = id;
      if (hoverId !== null) map.setFeatureState({ source: 'tracts', id: hoverId }, { hover: true });
    };
    map.on('mousemove', 'tracts-hit', e => setHover(e.features[0]?.id ?? null));
    map.on('mouseleave', 'tracts-hit', () => setHover(null));


    // ---- layer menu and legends ----
    const panel = document.getElementById('layer-panel');
    const boxes = Array.from(panel.querySelectorAll('input[data-layer]'));
    const boxFor = id => boxes.find(b => b.dataset.layer === id);

    // show or hide a layer, and keep its checkbox and legend in sync
    function setLayer(id, on) {
      map.setLayoutProperty(id, 'visibility', on ? 'visible' : 'none');
      const box = boxFor(id);
      if (!box) return;
      box.checked = on;
      if (box.dataset.legend) document.getElementById(box.dataset.legend).hidden = !on;
    }

    boxes.forEach(box => {
      setLayer(box.dataset.layer, box.checked);                                     // match the map to the menu at start
      box.addEventListener('change', () => {
        setLayer(box.dataset.layer, box.checked);

        // only one fill layer at a time:
        // Priority Score on -> Underserved off; Priority Score off -> Underserved on
        if (box.dataset.layer === 'priority') setLayer('underserved', !box.checked);
        // Underserved on -> Priority Score off
        if (box.dataset.layer === 'underserved' && box.checked) setLayer('priority', false);
      });
    });

    // collapse / expand the menu (collapsed at start on phones)
    const toggle = panel.querySelector('.layer-panel-toggle');
    const setCollapsed = c => {
      panel.classList.toggle('collapsed', c);
      toggle.setAttribute('aria-expanded', String(!c));
    };
    setCollapsed(window.matchMedia('(max-width: 600px)').matches);
    toggle.addEventListener('click', () => setCollapsed(!panel.classList.contains('collapsed')));


    // ---- label toggle: basemap place names on/off ----
    let labelsOn = false;
    const btn = document.querySelector('#label-control .label-toggle');
    btn.addEventListener('click', () => {
      labelsOn = !labelsOn;
      labelIds.forEach(id => map.setLayoutProperty(id, 'visibility', labelsOn ? 'visible' : 'none'));
      btn.textContent = labelsOn ? 'Labels: On' : 'Labels: Off';
    });
  });

  // report data or style problems in the browser console
  map.on('error', e => console.error(e.error || e));
}


main().catch(err => console.error('Map failed to load:', err));
