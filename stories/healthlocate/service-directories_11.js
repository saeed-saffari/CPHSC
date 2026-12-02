/* Version 11: supplied physiotherapy, blood-collection, mental-health and same-day-care directories.
   Load after pharmacy-directory.js and before service-cache_6.js. */
(function () {
  'use strict';
  const originalFetch = window.localFetch;
  const configs = {
    physiotherapy: {file:'hrm_physiotherapy.csv', label:'HRM physiotherapy directory'},
    laboratory: {file:'hrm_medical_labs.csv', label:'HRM blood-collection directory'},
    walkin: {file:'ns_walk_in_clinics.csv', label:'Nova Scotia walk-in and same-day-care directory'},
    mental_health: {file:'ns_mental_health.csv', label:'Nova Scotia mental-health and addictions directory'},
  };
  const pending = new Map();
  const escape = value => String(value ?? '').replace(/[&<>"']/g, c => ({'&':'&amp;','<':'&lt;','>':'&gt;','"':'&quot;',"'":'&#39;'}[c]));
  const safeURL = value => /^https?:\/\//i.test(value || '') ? escape(value) : null;
  function parseDirectoryCSV(text) {
    const rows = []; let row = [], cell = '', quoted = false;
    text = text.replace(/^\uFEFF/, '');
    for (let i = 0; i < text.length; i++) {
      const c = text[i];
      if (quoted) {
        if (c === '"' && text[i + 1] === '"') { cell += '"'; i++; }
        else if (c === '"') quoted = false;
        else cell += c;
      } else if (c === '"' && cell === '') quoted = true;
      else if (c === ',') { row.push(cell); cell = ''; }
      else if (c === '\n' || c === '\r') {
        if (c === '\r' && text[i + 1] === '\n') i++;
        row.push(cell); if (row.some(value => value.trim())) rows.push(row);
        row = []; cell = '';
      } else cell += c;
    }
    if (quoted) throw Error('Invalid CSV quoting');
    if (cell || row.length) { row.push(cell); rows.push(row); }
    const header = rows.shift();
    const required = ['place_id', 'name', 'address', 'latitude', 'longitude', 'source_checked_date', 'access_notes', 'source_name'];
    if (!header || required.some(key => !header.includes(key))) throw Error('Missing service CSV columns');
    const ids = new Set();
    return rows.map(values => {
      if (values.length !== header.length) throw Error('Invalid service CSV row');
      const p = Object.fromEntries(header.map((key, i) => [key, values[i].trim()]));
      const lat = Number(p.latitude), lng = Number(p.longitude);
      if (!p.place_id || ids.has(p.place_id)) throw Error('Missing or duplicate service ID');
      ids.add(p.place_id);
      const hasCoordinates = !!p.latitude && !!p.longitude && Number.isFinite(lat) && Number.isFinite(lng) && Math.abs(lat) <= 90 && Math.abs(lng) <= 180;
      return {...p, latitude:hasCoordinates ? lat : null, longitude:hasCoordinates ? lng : null, regular_hours:[],
        last_checked:(p.source_checked_date || '').split('T')[0] || 'date unavailable'};
    });
  }
  function loadDirectory(category) {
    if (!pending.has(category)) pending.set(category,
      fetch('./data/source/' + configs[category].file, {cache:'no-cache'})
        .then(r => { if (!r.ok) throw Error('Directory unavailable'); return r.text(); })
        .then(parseDirectoryCSV)
        .catch(error => { pending.delete(category); throw error; }));
    return pending.get(category);
  }
  function distance(lat, lng, a, b) {
    const rad = Math.PI / 180;
    const h = Math.sin((a - lat) * rad / 2) ** 2 + Math.cos(lat * rad) * Math.cos(a * rad) * Math.sin((b - lng) * rad / 2) ** 2;
    return 2 * 6371 * Math.asin(Math.min(1, Math.sqrt(h)));
  }
  async function fallback(path, note) {
    const r = await originalFetch(path);
    if (!r.ok) return r;
    const items = await r.json();
    return new Response(JSON.stringify(items.map(item => ({...item, source_note:note}))), {headers:{'Content-Type':'application/json'}});
  }
  window.localFetch = async function (path) {
    const u = new URL(path, 'https://local.invalid'), category = u.searchParams.get('category');
    if (u.pathname !== '/api/services' || !Object.hasOwn(configs, category)) return originalFetch(path);
    const latText=u.searchParams.get('lat'), lngText=u.searchParams.get('lng');
    const lat=Number(latText), lng=Number(lngText), config=configs[category];
    if (!latText || !lngText || !Number.isFinite(lat) || !Number.isFinite(lng) || Math.abs(lat)>90 || Math.abs(lng)>180)
      return new Response('{"detail":"Invalid coordinates."}', {status:400});
    let directory;
    try { directory = await loadDirectory(category); }
    catch { return fallback(path, 'Source: OpenStreetMap. The supplied ' + config.label + ' could not be loaded.'); }
    // Missing business_status means unknown, not closed. Do not invent an operational status.
    const excluded = directory.filter(p => p.latitude === null || p.longitude === null).length;
    const nearest = directory.filter(p => p.latitude !== null && p.longitude !== null && (!p.business_status || p.business_status === 'OPERATIONAL'))
      .map(p => ({...p, distance:distance(lat,lng,p.latitude,p.longitude)}))
      .filter(p => p.distance <= 10)
      .sort((a,b) => a.distance-b.distance || a.place_id.localeCompare(b.place_id)).slice(0,5);
    if (!nearest.length) return fallback(path, 'Source: OpenStreetMap. The supplied ' + config.label + ' sample has no geocoded entries within 10 km.');
    const items = nearest.map(p => ({
      // These CSV place_id fields are internal record IDs; never pass them as Google Place IDs.
      source_id:p.place_id,
      name:escape(p.name), address:escape(p.address), phone:escape(p.phone), website:safeURL(p.website),
      distance_km:Math.round(p.distance*10)/10, hours:null,
      service_type:escape(p.service_type), programs:escape(p.listed_programs),
      access_notes:escape([p.access_mode, p.access_notes].filter(Boolean).join('. ')),
      schedule_note:p.schedule_status ? escape('Recorded schedule (' + p.last_checked + '): ' + p.schedule_status) : null,
      source_label:escape(p.source_name), source_url:safeURL(p.source_url),
      maps_url:'https://www.google.com/maps/search/?'+new URLSearchParams({api:'1',query:p.name+', '+p.address}),
      source_note:'Source: supplied ' + config.label + ' (sample coverage), checked ' + escape(p.last_checked) + '.' + (excluded ? ' ' + excluded + ' records without usable coordinates are excluded from distance ranking.' : ''),
      coordinate_licence_url:safeURL(p.coordinate_licence_url),
      coordinate_source_url:safeURL(p.coordinate_source_url),
    }));
    return new Response(JSON.stringify(items), {headers:{'Content-Type':'application/json'}});
  };
})();
