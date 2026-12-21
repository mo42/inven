/*
 * parallel-plots: parallel sets and parallel coordinates in one view.
 *
 * Every dimension is a horizontal band; bands are stacked vertically and can
 * be reordered by dragging. Categorical dimensions are bars split into
 * segments (one per category), quantitative and date dimensions are
 * histograms on an axis. Items that lack a value get an "n/a" segment/box.
 *
 * Neighbouring bands are connected item by item: an item leaves the upper
 * band at a port on its bottom edge and enters the lower band at a port on its
 * top edge, at the same x on both (as in alluvial diagrams), so connections
 * run straight through a band. Within a category segment, selected items
 * come first, then items are ordered by their position in the other bands,
 * nearest first, so between two categorical bands the connections form
 * ribbons (drawn merged, as in parallel sets); towards a quantitative band
 * they fan out to the item's bar (as in parallel coordinates), spread across
 * its width, and run on into the histogram, fading out above the bar. A segment's
 * fill shows its selected share: stacked by colour in the band that defines
 * the colours (whose items are ordered by colour first), a neutral block
 * elsewhere (the ribbons show the colours), lining up with the connections.
 *
 * Categorical values can be sets: an item with the categories ['book', 'tool']
 * (an array, or a string split at the dimension's `separator`) is a member of
 * both segments. Layout and connections work on memberships: segment widths
 * count the items that have the category, and an item with k categories in
 * one band and m in the next is connected k × m times, each piece taking
 * 1/m of its slot above and 1/k of its slot below, so every slot is filled
 * exactly once and ribbons count items (e.g. "book and in the basement").
 *
 * Categories have no natural order, so by default the segments of adjacent
 * categorical bands are ordered to minimise ribbon crossings (weighted by the
 * ribbons' item counts): correlated categories, such as tools and the
 * basement, end up above each other. A number, date or map band next to
 * them is an anchor (a map by longitude): towards it, categories are ordered exactly to minimise line
 * crossings, so they run from low to high values. "Other" and "n/a" stay at
 * the end. The alternative order is by size (most frequent first).
 *
 * Filters (segment clicks, histogram brushes, ribbon clicks) select items;
 * selected items are coloured by the "colour by" dimension, the others stay
 * as faint grey context. An item in several categories of that dimension is
 * split between their colours, 1/k each, like its slots.
 *
 * Other designs connect the bands with lines only, ribbons only (numbers and
 * dates in a few ranges), or ribbons and bundled lines; see DESIGNS.
 *
 * Requires d3 v7. In a browser, load d3 first: this script then defines the
 * globals `ParallelPlots` and `createParallelPlots`. With CommonJS, it requires 'd3' and
 * exports the same functions.
 */

(function (root, factory) {
  if (typeof module === 'object' && module.exports) {
    module.exports = factory(require('d3'))
  } else {
    root.ParallelPlots = factory(root.d3)
    root.createParallelPlots = root.ParallelPlots.createParallelPlots
  }
})(typeof self !== 'undefined' ? self : this, function (d3) {
  'use strict'

  const VERSION = '0.1.0'
  const PLOTS_OTHER = '\u0000other'
  const PLOTS_MISSING = '\u0000missing'
  let instances = 0 // for unique ids of SVG definitions
  /*
   * How neighbouring bands are connected:
   * - 'hybrid': ribbons between categorical bands (parallel sets), one line
   *   per item towards numbers and dates (parallel coordinates);
   * - 'lines': one line per item everywhere (as generalised parallel
   *   coordinate plots);
   * - 'ribbons': ribbons everywhere, numbers and dates aggregated by
   *   histogram bin (as hammock plots and binned parallel sets);
   * - 'bundled': as 'hybrid', with the lines bundled between groups;
   * - 'adaptive': per pair of bands, 'hybrid', 'bundled' or 'ribbons',
   *   depending on how many connections there are per pixel.
   */
  const DESIGNS = ['hybrid', 'lines', 'ribbons', 'bundled', 'adaptive']
  const DESIGN_NAMES = [
    ['hybrid', 'ribbons and lines'],
    ['lines', 'lines only'],
    ['ribbons', 'ribbons only'],
    ['bundled', 'ribbons and bundled lines'],
    ['adaptive', 'adaptive (by density)'],
  ]
  const ISO_DATE =/^\d{4}-\d{2}-\d{2}([T ][\d:.]+(Z|[+-]\d{2}:?\d{2})?)?$/

  // Latitudes shown in geographic bands (the rest of the poles is cut off).
  // Numbers where at least this share of the values repeat an earlier value
  // exactly, or fall on the same few pixels as another value (CROWDED_PX),
  // get a histogram; others a plain axis.
  const REPEATED_SHARE = 0.5
  const CROWDED_PX = 3
  // Share of the free width between bundles that is kept as gaps.
  const BUNDLE_GAP_SHARE = 0.75
  // Width of the groups whose lines share a bundle.
  const BUNDLE_GROUP_PX = 180
  // Categorical bands with up to this many movable segments are ordered
  // exactly (dynamic programming over subsets, 2^k states).
  const EXACT_SEGMENTS = 14
  // Maps: drops for at most this many selected locations, otherwise stubs of
  // GEO_STUB px at the connected edges; points within GEO_CELL px merge into
  // pies of radius GEO_R·√count, scaled down so the largest is GEO_MAX_R
  // (but at least GEO_MIN_R).
  const GEO_FULL_DROPS = 30
  const GEO_STUB = 14
  const GEO_CELL = 8
  const GEO_R = 2.2
  const GEO_MAX_R = 14
  const GEO_MIN_R = 2
  const PROJECTIONS = ['equirectangular', 'equalEarth']
  const GEO_TOP = 78
  const GEO_BOTTOM = -58
  const mod = (a, m) => ((a % m) + m) % m
  const wrapLon = lon => mod(lon + 180, 360) - 180

  /*
   * One location as [lon, lat], or null: {lat, lon} (also lng, long,
   * latitude, longitude), a GeoJSON Point, or (for dimensions declared as
   * 'geo') a [lon, lat] pair, in GeoJSON order.
   */
  function toLocation (v, pairs) {
    if (!v || typeof v !== 'object') return null
    let lon, lat
    if (Array.isArray(v)) {
      if (!pairs || v.length !== 2) return null
      ;[lon, lat] = v
    } else if (v.type === 'Point' && Array.isArray(v.coordinates)) {
      ;[lon, lat] = v.coordinates
    } else {
      lat = v.lat ?? v.latitude
      lon = v.lon ?? v.lng ?? v.long ?? v.longitude
    }
    lon = Number(lon)
    lat = Number(lat)
    if (!Number.isFinite(lon) || !Number.isFinite(lat) || Math.abs(lat) > 90) return null
    return [wrapLon(lon), lat]
  }

  function formatLon (lon) {
    const a = Math.round(Math.abs(lon))
    return a === 0 || a === 180 ? `${a}°` : `${a}°${lon > 0 ? 'E' : 'W'}`
  }

  function formatLocation ([lon, lat]) {
    const f = d3.format('.2~f')
    return `${f(Math.abs(lat))}°${lat >= 0 ? 'N' : 'S'} ${f(Math.abs(lon))}°${lon >= 0 ? 'E' : 'W'}`
  }

  function titleCase (key) {
    const words = String(key).replace(/([a-z\d])([A-Z])/g, '$1 $2').replace(/[_-]+/g, ' ').trim()
    return words.charAt(0).toUpperCase() + words.slice(1)
  }

  /**
   * Guess dimension definitions from the items: numbers become 'number'
   * dimensions, ISO dates ('2024-05-01', with an optional time) 'date'
   * dimensions, locations ({lat, lon} objects) 'geo' dimensions, and
   * strings, booleans and arrays of strings 'categorical' ones. Arrays of
   * numbers, dates or locations are sets of them. Skipped: ids ('id', 'fooId', 'foo_id'), nested objects, and text
   * that is almost unique per item (names, descriptions): categorical fields
   * with more than `maxDistinct` distinct values or with more distinct values
   * than half the items that have them.
   * @param items array of plain objects
   * @param options {maxDistinct (default 50), sample: number of items to
   *   look at (default 1000)}
   * @returns array of {key, label, type}
   */
  function inferDimensions (items, options = {}) {
    const sample = items.slice(0, options.sample || 1000)
    const maxDistinct = options.maxDistinct || 50
    const keys = []
    sample.forEach(it => Object.keys(it || {}).forEach(k => { if (!keys.includes(k)) keys.push(k) }))
    const dims = []
    for (const key of keys) {
      if (/^(id|Id|ID)$|[a-z]Id$|_(id|ID)$/.test(key)) continue
      const values = sample.map(it => it[key]).filter(v => v !== null && v !== undefined && v !== '')
      if (!values.length) continue
      let type
      // Numbers and dates can be sets too: [1.2, 3.3], ['2024-01-02', '2025-03-04'].
      const all = test => values.every(v => (Array.isArray(v) ? v.every(test) : test(v))) &&
        values.some(v => !Array.isArray(v) || v.length)
      const isDate = v => typeof v === 'string' && ISO_DATE.test(v) && Number.isFinite(Date.parse(v))
      if (all(v => typeof v === 'number')) type = 'number'
      else if (all(isDate)) type = 'date'
      else if (all(v => toLocation(v, false) !== null)) type = 'geo'
      else if (values.every(v => typeof v === 'string' || typeof v === 'boolean' ||
        (Array.isArray(v) && v.every(t => typeof t === 'string' || typeof t === 'number')))) type = 'categorical'
      else continue
      if (type === 'categorical') {
        const distinct = new Set(values.flatMap(v => (Array.isArray(v) ? v : [v])).map(String))
        if (distinct.size > maxDistinct || (distinct.size > 2 && distinct.size > values.length / 2)) continue
      }
      dims.push({ key, label: titleCase(key), type })
    }
    return dims
  }

  function defaultDescribe (item, i) {
    for (const k of ['label', 'name', 'title', 'description']) {
      if (item && item[k] !== null && item[k] !== undefined && item[k] !== '') return String(item[k])
    }
    return `#${i + 1}`
  }

  /**
   * Create a parallel-plots view in `container` (an element). See README.md.
   * @param container element that receives the view
   * @param items array of plain objects, one per item
   * @param options {dimensions, active, colorBy, maxCategories, segmentOrder
   *   ('crossings' (default) or 'size'), describe, id, noun, onChange, state}
   * @returns {{setItems, setActive, setColorBy, setSegmentOrder, setContext,
   *   getState, setState, clearFilters, selected, filtered, hasFilters,
   *   destroy}}
   */
  const createParallelPlots = function (container, items, options = {}) {
    const config = {
      dimensions: options.dimensions || null, // null: inferred from the items
      maxCategories: options.maxCategories || 10,
      projection: PROJECTIONS.includes(options.projection) ? options.projection : 'equirectangular',
      segmentOrder: options.segmentOrder || 'crossings',
      design: DESIGNS.includes(options.design) ? options.design : 'hybrid',
      bundling: Number.isFinite(options.bundling) ? Math.max(0, Math.min(1, options.bundling)) : 0.85,
      designSelector: !!options.designSelector,
      // Connections per pixel of width from which 'adaptive' bundles lines,
      // and from which it draws ribbons only.
      adaptive: { bundle: 1, aggregate: 4, ...(options.adaptive || {}) },
      describe: options.describe || defaultDescribe,
      id: options.id || ((item, i) => i),
      noun: options.noun || ['item', 'items'],
      land: options.land || null, // GeoJSON of land for maps (else ParallelPlots.land)
      onChange: options.onChange || (() => {}),
    }
    let pendingState = options.state || null // applied once the items are prepared
    const countText = k => `${k} ${k === 1 ? config.noun[0] : config.noun[1]}`
    const valueOf = (def, item) => (def.value ? def.value(item) : item[def.key])

    // Geometry (pixels)
    const G = {
      marginX: 12,
      top: 8,
      labelH: 24,
      catH: 26,
      histH: 48,
      rugH: 16, // band of a number axis without a histogram
      axisH: 20,
      gap: 78,
      naW: 46,
      naGap: 10,
      sideLabelW: 128, // label column on wide screens
      otherIndent: 24, // per level of "Other" breakdown: the band
      otherLabelIndent: 12, // and its label
      sideLabelMinWidth: 640,
      segPad: 3,
      bottom: 12,
    }

    const COLORS = d3.schemeTableau10
    const GREY_OTHER = '#9aa1a9'
    const GREY_MISSING = '#c3c8ce'
    const CONTEXT = '#d9dde2'
    // Colour key of grey connections: those to a number, date or map band.
    const NEUTRAL = -2
    const collator = new Intl.Collator(undefined, { numeric: true, sensitivity: 'base' })
    const formatNumber = d3.format(',.2~f')
    // Whole numbers below 10,000 (years, counts) are shown without
    // thousands separators: 1910, not 1,910.
    const formatPlain = d3.format('d')
    const isPlain = dim => dim.integer && Math.max(Math.abs(dim.extent[0]), Math.abs(dim.extent[1])) < 1e4
    const formatValue = (dim, v) => (dim.type === 'date' ? formatDate(v) : isPlain(dim) ? formatPlain(v) : formatNumber(v))
    const formatDate = d3.utcFormat('%Y-%m-%d')

    // ---------------------------------------------------------------- state --
    const state = {
      items: [],
      dims: new Map(), // key -> prepared dimension
      order: [], // active dimension keys, top to bottom
      filters: new Map(), // key -> {kind: 'set', values: Set} | {kind: 'range', range: [lo, hi]}
      colorBy: undefined,
      segmentOrder: config.segmentOrder, // 'crossings' | 'size'
      design: config.design, // see DESIGNS
      metrics: null, // of the last render, see metrics()
      pairModes: [], // per pair of neighbouring bands: {mode, density}
      geoCenter: new Map(), // key -> longitude at the centre of a scrolled geographic band
      projection: new Map(), // key -> projection of a geographic band, when changed
      geoWidth: new Map(), // key -> width of its map in pixels
      panning: false, // scrolling a map: draw without transitions
      bundleCount: 0,
      segmentOrders: new Map(), // key -> segments in display order
      segmentOrdersFor: null, // signature the orders were computed for
      segmentX: new Map(), // "key|segment" -> x0 last drawn (for animation)
      selected: new Uint8Array(0), // passes the view's filters and the context
      own: new Uint8Array(0), // passes the view's filters
      context: null, // (item, index) => boolean: filters outside the view
      width: 0,
      dragging: null,
    }

    // ------------------------------------------------------------------ DOM --
    const root = d3.select(container).classed('parallel-plots', true)
    root.selectAll('*').remove()
    const header = root.append('div').attr('class', 'parallel-plots-header')
    const chipBar = header.append('div').attr('class', 'parallel-plots-chips')
    const status = header.append('div').attr('class', 'parallel-plots-status')
    const legend = root.append('div').attr('class', 'parallel-plots-legend')
    const svg = root.append('svg').attr('class', 'parallel-plots-svg')
    // Mask of the connections: fades lines out above histogram bars.
    const uid = `parallel-plots-${++instances}`
    const defs = svg.append('defs')
    const fade = defs.append('linearGradient').attr('id', `${uid}-fade`)
      .attr('x1', 0).attr('y1', 0).attr('x2', 0).attr('y2', 1)
    fade.append('stop').attr('offset', 0).attr('stop-color', '#fff')
    fade.append('stop').attr('offset', 1).attr('stop-color', '#000')
    const mask = defs.append('mask').attr('id', `${uid}-mask`)
      .attr('maskUnits', 'userSpaceOnUse').attr('x', 0).attr('y', 0)
    const maskBase = mask.append('rect').attr('fill', '#fff').attr('x', 0).attr('y', 0)
    const connectionLayer = svg.append('g').attr('class', 'parallel-plots-connections')
      .attr('mask', `url(#${uid}-mask)`)
    const rowLayer = svg.append('g').attr('class', 'parallel-plots-rows')
    const tooltip = d3.select(document.body).append('div').attr('class', 'parallel-plots-tooltip').style('display', 'none')

    // ------------------------------------------------------------ data prep --
    function normalizeText (v) {
      if (v === null || v === undefined) return null
      const s = String(v).trim()
      return s === '' ? null : s
    }

    // The set of categories of one item: arrays as they are, strings split at
    // the dimension's separator (if any). Blank entries and duplicates are dropped.
    function parseTags (def, v) {
      let parts
      if (Array.isArray(v)) parts = v
      else if (v === null || v === undefined) parts = []
      else if (def.separator) parts = String(v).split(def.separator)
      else parts = [v]
      return [...new Set(parts.map(normalizeText).filter(t => t !== null))]
    }

    // The values of one item in a number or date dimension, smallest first:
    // arrays as they are, strings split at the dimension's separator (if
    // any). Missing and invalid entries and duplicates are dropped.
    function parseValues (def, v) {
      let parts
      if (Array.isArray(v)) parts = v
      else if (typeof v === 'string' && def.separator) parts = v.split(def.separator)
      else parts = [v]
      const values = parts.map(x => parseValue(def, typeof x === 'string' ? x.trim() : x)).filter(x => x !== null)
      return [...new Set(values)].sort((a, b) => a - b)
    }

    // The locations of one item: one, or an array of them; duplicates dropped.
    // Distinct values by bit pattern: Object.is keeps -0 and 0 apart, as a
    // Set of numbers does not.
    function distinctCount (values) {
      const seen = new Set()
      for (const v of values) seen.add(Object.is(v, -0) ? '-0' : v)
      return seen.size
    }

    function parseLocations (v) {
      if (v === null || v === undefined) return []
      const one = toLocation(v, true)
      const list = one ? [one] : Array.isArray(v) ? v.map(x => toLocation(x, true)).filter(Boolean) : []
      const seen = new Set()
      return list.filter(l => !seen.has(String(l)) && seen.add(String(l)))
    }

    /*
     * The longitude at the centre of a geographic band when the user has not
     * scrolled it: the map is cut in the middle of the widest stretch of
     * longitudes without any location, so no region is favoured and no
     * cluster of locations is split at the edges.
     */
    function defaultCenter (lons) {
      if (!lons.length) return 0
      const s = [...new Set(lons)].sort((a, b) => a - b)
      let best = s[0] + 360 - s[s.length - 1]
      let cut = s[s.length - 1] + best / 2
      for (let k = 1; k < s.length; k++) {
        if (s[k] - s[k - 1] > best) {
          best = s[k] - s[k - 1]
          cut = s[k - 1] + best / 2
        }
      }
      return wrapLon(cut + 180)
    }

    function parseValue (def, v) {
      if (v === null || v === undefined || v === '') return null
      if (def.type === 'date') {
        const t = Date.parse(v)
        return Number.isFinite(t) ? t : null
      }
      const n = Number(v)
      return Number.isFinite(n) ? n : null
    }

    function prepareDimension (def) {
      const dim = { ...def, label: def.label == null || def.label === '' ? titleCase(String(def.key)) : String(def.label) }
      const n = state.items.length
      if (def.type === 'categorical') {
        const tags = def.tags || state.items.map(it => parseTags(def, valueOf(def, it)))
        delete dim.tags
        const counts = d3.rollup(tags.flat(), v => v.length, v => v)
        const sorted = [...counts].sort((a, b) => b[1] - a[1] || collator.compare(a[0], b[0]))
        // Keep all categories when only one would end up in "Other".
        const keep = sorted.length <= config.maxCategories + 1 ? sorted.length : config.maxCategories
        const kept = new Set(sorted.slice(0, keep).map(d => d[0]))
        dim.otherValues = sorted.slice(keep)
        dim.raw = tags
        // Segments of each item, in the item's own order (the first one decides
        // its colour); several rare categories share one "Other" membership.
        dim.setsOf = tags.map(ts => ts.length
          ? [...new Set(ts.map(t => (kept.has(t) ? t : PLOTS_OTHER)))]
          : [PLOTS_MISSING])
        dim.segments = sorted.slice(0, keep).map(d => d[0])
        if (dim.otherValues.length) dim.segments.push(PLOTS_OTHER)
        dim.hasMissing = tags.some(ts => ts.length === 0)
        if (dim.hasMissing) dim.segments.push(PLOTS_MISSING)
        dim.segmentIndex = new Map(dim.segments.map((s, i) => [s, i]))
        dim.segmentCount = d3.rollup(dim.setsOf.flat(), v => v.length, v => v)
        dim.memberships = d3.sum(dim.setsOf, ss => ss.length)
        dim.multi = dim.setsOf.some(ss => ss.length > 1)
        dim.empty = counts.size === 0
      } else if (def.type === 'geo') {
        // valuesOf[i]: the item's locations as [lon, lat]; values[i] the first.
        dim.valuesOf = state.items.map(it => parseLocations(valueOf(def, it)))
        dim.values = dim.valuesOf.map(ls => ls[0] || null)
        const present = dim.valuesOf.flat()
        dim.hasMissing = dim.valuesOf.some(ls => ls.length === 0)
        dim.empty = present.length === 0
        dim.multi = dim.valuesOf.some(ls => ls.length > 1)
        dim.memberships = present.length
        dim.center = defaultCenter(present.map(l => l[0]))
        dim.projection = PROJECTIONS.includes(def.projection) ? def.projection : config.projection
      } else {
        // valuesOf[i]: all values of item i (several for sets of numbers),
        // values[i]: its smallest value, or null.
        dim.valuesOf = state.items.map(it => parseValues(def, valueOf(def, it)))
        dim.values = dim.valuesOf.map(vs => (vs.length ? vs[0] : null))
        const present = dim.valuesOf.flat()
        dim.hasMissing = dim.valuesOf.some(vs => vs.length === 0)
        dim.empty = present.length === 0
        dim.multi = dim.valuesOf.some(vs => vs.length > 1)
        dim.memberships = present.length
        // Numbers whose values often repeat exactly (counts, months, ratings,
        // prices in steps) get a histogram, which shows how many share each
        // value. For the others, it depends on the pixels: a plain axis as
        // in parallel coordinates, with every item at its exact value, while
        // the values are visually distinct, and a histogram once they crowd
        // (see chooseDisplay). Integer histograms get a bar per number.
        // Dates get a histogram.
        dim.extent = present.length ? [present.reduce((a, b) => Math.min(a, b)), present.reduce((a, b) => Math.max(a, b))] : [0, 1]
        dim.integer = def.type === 'number' && present.length > 0 && present.every(Number.isInteger)
        dim.repeated = present.length ? 1 - distinctCount(present) / present.length : 0
        dim.discrete = def.type === 'number' && present.length > 1 && dim.repeated >= REPEATED_SHARE
        dim.fixedDisplay = def.display === 'histogram' || def.display === 'axis'
          ? def.display
          : (def.type === 'date' || dim.discrete ? 'histogram' : null)
        dim.display = dim.fixedDisplay || 'axis' // set per width by chooseDisplay
        dim.present = present
        if (dim.extent[0] === dim.extent[1]) dim.extent = [dim.extent[0] - 1, dim.extent[1] + 1]
      }
      return dim
    }

    // ------------------------------------------------- "Other" breakdowns --
    /*
     * While a band's "Other" segment is selected, a band of the same name
     * appears directly below it with the categories that "Other" combines,
     * the largest first (and its own "Other" when there are many). Items
     * without any of them are in its "not in Other" segment. The band
     * disappears again with the selection; it has no chip. It is indented
     * by one step per level, and if its parent colours the items, it takes
     * over the colours: its largest categories get colours, the rest of the
     * items turn grey. Without it, the colours return to the parent.
     */
    const otherKey = key => `${key}\u0000other`
    const otherDepth = dim => {
      let depth = 0
      for (let d = dim; d && d.parent; d = state.dims.get(d.parent)) depth++
      return depth
    }
    // "Category › Other › Other", for the legend.
    const fullLabel = dim => (dim.parent && state.dims.has(dim.parent) ? `${fullLabel(state.dims.get(dim.parent))} › ` : '') + dim.label

    function otherSelected (key) {
      const dim = state.dims.get(key)
      const f = state.filters.get(key)
      return !!(dim && dim.type === 'categorical' && dim.otherValues.length &&
        state.order.includes(key) && f && f.kind === 'set' && f.values.has(PLOTS_OTHER))
    }

    function otherDimension (parent) {
      const rare = new Set(parent.otherValues.map(d => d[0]))
      return prepareDimension({
        key: otherKey(parent.key),
        label: 'Other',
        type: 'categorical',
        parent: parent.key,
        missingLabel: 'not in Other',
        tags: parent.raw.map(ts => ts.filter(t => rare.has(t))),
      })
    }

    // Adds and removes the breakdown bands to match the filters. Returns
    // whether anything changed.
    function syncOtherDims () {
      let changed = false
      for (let again = true; again;) {
        again = false
        for (const [key, dim] of state.dims) {
          if (!dim.parent || otherSelected(dim.parent)) continue
          state.dims.delete(key)
          state.order = state.order.filter(k => k !== key)
          state.filters.delete(key)
          if (state.colorBy === key) {
            // Back to the nearest band still shown (nested breakdowns go first
            // or last, depending on the order of the map).
            let up = dim.parent
            while (!state.order.includes(up) && up.endsWith(otherKey(''))) up = up.slice(0, -otherKey('').length)
            state.colorBy = state.order.includes(up) ? up : null
          }
          again = true
        }
        for (const key of state.order.slice()) {
          const child = otherKey(key)
          if (!otherSelected(key) || state.dims.has(child)) continue
          state.dims.set(child, otherDimension(state.dims.get(key)))
          if (!state.order.includes(child)) state.order.splice(state.order.indexOf(key) + 1, 0, child)
          if (state.colorBy === key) state.colorBy = child
          again = true
        }
        changed = changed || again
      }
      return changed
    }

    function setItems (newItems) {
      state.items = newItems
      if (!options.dimensions) config.dimensions = inferDimensions(newItems)
      state.dims = new Map(config.dimensions.map(def => [def.key, prepareDimension(def)]))
      state.segmentOrdersFor = null // the categories may have changed
      // Before pruning, so breakdown bands keep their place and filters.
      syncOtherDims()
      const wanted = options.active || config.dimensions.map(d => d.key)
      state.order = (state.order.length ? state.order : wanted).filter(k => state.dims.has(k) && !state.dims.get(k).empty)
      state.filters = new Map([...state.filters].filter(([k]) => state.dims.has(k)))
      // colorBy: undefined = not chosen yet, null = no colours.
      if (state.colorBy === undefined || (state.colorBy !== null && !state.dims.has(state.colorBy))) {
        state.colorBy = options.colorBy !== undefined
          ? (state.dims.has(options.colorBy) ? options.colorBy : null)
          : state.order.find(k => state.dims.get(k).type === 'categorical') || null
      }
      if (pendingState) {
        applyState(pendingState)
        pendingState = null
      }
      render()
    }

    // ---------------------------------------------------------- saved state --
    // Bands, colours, category order and filters as plain JSON, e.g. to keep
    // them across page loads.
    function getState () {
      return {
        active: state.order.slice(),
        colorBy: state.colorBy === undefined ? null : state.colorBy,
        segmentOrder: state.segmentOrder,
        design: state.design,
        filters: [...state.filters].map(([key, f]) => (f.kind === 'set'
          ? { key, values: [...f.values] }
          : f.kind === 'box'
            ? { key, box: { lon: f.lon.slice(), lat: f.lat.slice() } }
            : { key, range: f.range.slice() })),
        geo: Object.fromEntries(state.geoCenter),
        projection: Object.fromEntries(state.projection),
      }
    }

    // Applies what still fits the items: unknown dimensions and categories
    // that no longer exist are dropped.
    function applyState (saved) {
      if (!saved || typeof saved !== 'object') return
      // Breakdowns of "Other" exist only once their parent's filter is set,
      // so apply again until no new ones appear.
      for (let pass = 0; pass < 20; pass++) {
        applyStateOnce(saved)
        if (!syncOtherDims()) break
      }
    }

    function applyStateOnce (saved) {
      const usable = k => state.dims.has(k) && !state.dims.get(k).empty
      if (Array.isArray(saved.active)) state.order = [...new Set(saved.active)].filter(usable)
      if (saved.colorBy === null || usable(saved.colorBy)) state.colorBy = saved.colorBy
      if (saved.segmentOrder === 'size' || saved.segmentOrder === 'crossings') state.segmentOrder = saved.segmentOrder
      if (DESIGNS.includes(saved.design)) state.design = saved.design
      if (saved.geo && typeof saved.geo === 'object') {
        for (const [key, lon] of Object.entries(saved.geo)) {
          if (usable(key) && state.dims.get(key).type === 'geo' && Number.isFinite(lon)) state.geoCenter.set(key, wrapLon(lon))
        }
      }
      if (saved.projection && typeof saved.projection === 'object') {
        for (const [key, name] of Object.entries(saved.projection)) {
          if (usable(key) && state.dims.get(key).type === 'geo' && PROJECTIONS.includes(name)) state.projection.set(key, name)
        }
      }
      if (Array.isArray(saved.filters)) {
        state.filters = new Map()
        for (const f of saved.filters) {
          if (!f || !usable(f.key)) continue
          const dim = state.dims.get(f.key)
          if (dim.type === 'categorical' && Array.isArray(f.values)) {
            const values = new Set(f.values.filter(v => dim.segmentIndex.has(v)))
            if (values.size) state.filters.set(f.key, { kind: 'set', values })
          } else if (dim.type === 'geo' && f.box && [f.box.lon, f.box.lat].every(r => Array.isArray(r) && r.length === 2 && r.every(Number.isFinite))) {
            state.filters.set(f.key, { kind: 'box', lon: f.box.lon.map(wrapLon), lat: [Math.min(...f.box.lat), Math.max(...f.box.lat)] })
          } else if (dim.type !== 'categorical' && dim.type !== 'geo' && Array.isArray(f.range) &&
            f.range.length === 2 && f.range.every(Number.isFinite)) {
            state.filters.set(f.key, { kind: 'range', range: [Math.min(...f.range), Math.max(...f.range)] })
          }
        }
      }
    }

    // -------------------------------------------------------- selection etc --
    function passes (dim, filter, i) {
      if (dim.type === 'categorical') return dim.setsOf[i].some(seg => filter.values.has(seg))
      if (filter.kind === 'box') return dim.valuesOf[i].some(l => inBox(filter, l))
      return dim.valuesOf[i].some(v => v >= filter.range[0] && v <= filter.range[1])
    }

    // A box on a map runs east from lon[0] to lon[1], so it may cross 180°.
    function inBox (box, [lon, lat]) {
      return lat >= box.lat[0] && lat <= box.lat[1] && mod(lon - box.lon[0], 360) <= mod(box.lon[1] - box.lon[0], 360) + 1e-9
    }

    function computeSelection () {
      const n = state.items.length
      const own = new Uint8Array(n).fill(1)
      state.filters.forEach((filter, key) => {
        const dim = state.dims.get(key)
        for (let i = 0; i < n; i++) if (own[i] && !passes(dim, filter, i)) own[i] = 0
      })
      // Items rejected by the context (filters outside the view) are drawn
      // as unselected, but do not count against the view's own filters.
      const sel = own.slice()
      if (state.context) {
        for (let i = 0; i < n; i++) if (sel[i] && !state.context(state.items[i], i)) sel[i] = 0
      }
      state.own = own
      state.selected = sel
    }

    /*
     * Colour keys (small integers) and their colours. `keys[i]` is the item's
     * first colour; `shares[i]` lists all of them: an item in several
     * categories of the colouring dimension is split evenly between their
     * colours (1/k each), just as its slots are split between its segments.
     */
    function computeColors () {
      const n = state.items.length
      const chosen = state.colorBy ? state.dims.get(state.colorBy) : null
      const dim = chosen && chosen.type !== 'geo' ? chosen : null // locations have no colours
      const keys = new Int32Array(n)
      let shares = null
      let palette = [COLORS[0]]
      let labels = []
      if (dim && dim.type === 'categorical') {
        palette = dim.segments.map((s, i) =>
          s === PLOTS_OTHER ? GREY_OTHER : s === PLOTS_MISSING ? GREY_MISSING : COLORS[i % COLORS.length])
        labels = dim.segments.map(s => segmentName(dim, s))
        shares = dim.setsOf.map(ss => ss.map(seg => dim.segmentIndex.get(seg)))
        for (let i = 0; i < n; i++) keys[i] = shares[i][0]
      } else if (dim) {
        // Quantitative: up to five quantile classes (fewer when values repeat,
        // e.g. many zeros) plus n/a. Class k holds values in (t[k-1], t[k]].
        const present = dim.values.filter(v => v !== null).sort(d3.ascending)
        const thresholds = [...new Set([0.2, 0.4, 0.6, 0.8].map(p => d3.quantileSorted(present, p)))]
          .filter(t => t < present[present.length - 1])
        const classes = thresholds.length + 1
        const fmt = v => formatValue(dim, v)
        palette = d3.quantize(t => d3.interpolateViridis(0.05 + 0.8 * t), Math.max(classes, 2)).slice(0, classes)
          .reverse().concat([GREY_MISSING])
        const bounds = [present[0], ...thresholds, present[present.length - 1]]
        labels = d3.range(classes).map(k => {
          const lo = bounds[k]
          const hi = bounds[k + 1]
          return lo === hi ? fmt(lo) : `${fmt(lo)} – ${fmt(hi)}`
        }).concat(['n/a'])
        for (let i = 0; i < n; i++) {
          const v = dim.values[i]
          keys[i] = v === null ? classes : d3.bisectLeft(thresholds, v)
        }
      }
      if (!shares) shares = Array.from(keys, k => [k])
      return { keys, shares, palette, labels, dim }
    }

    function segmentName (dim, seg) {
      if (seg === PLOTS_OTHER) return `Other (${dim.otherValues.length})`
      if (seg === PLOTS_MISSING) return dim.missingLabel || 'n/a'
      return seg
    }

    function formatItemValue (dim, i) {
      if (dim.type === 'categorical') return dim.raw[i].length ? dim.raw[i].join(', ') : segmentName(dim, PLOTS_MISSING)
      const vs = dim.valuesOf[i]
      if (!vs.length) return 'n/a'
      if (dim.type === 'geo') return vs.map(formatLocation).join('; ')
      return vs.map(v => formatValue(dim, v)).join(', ')
    }

    // ---------------------------------------------------------------- scales --
    function makeScale (dim, x0, x1) {
      let scale
      if (dim.type === 'date') scale = d3.scaleUtc()
      else if (dim.scale === 'symlog') scale = d3.scaleSymlog().constant(1)
      else scale = d3.scaleLinear()
      scale.domain(dim.extent).range([x0, x1])
      if (dim.type !== 'date' && dim.scale !== 'symlog') scale.nice()
      return scale
    }

    function symlogTicks (scale, maxTicks) {
      const [lo, hi] = scale.domain()
      const ticks = [0]
      for (let p = 1; p <= hi * 10; p *= 10) ticks.push(p)
      const inRange = ticks.filter(t => t >= lo && t <= hi)
      const step = Math.max(1, Math.ceil(inRange.length / maxTicks))
      return inRange.filter((_, k) => k % step === 0)
    }

    // ---------------------------------------------------------------- layout --
    /*
     * Wide screens: labels in a column left of the bands. Narrow screens:
     * labels above the bands; connections then end above the label.
     */
    /*
     * Axis or histogram for a number dimension without a fixed display: on
     * an axis, every line passes through its exact value, which only reads
     * while the values are visually distinct. Each value is put in the
     * CROWDED_PX-wide bucket of its position; when at least REPEATED_SHARE
     * of them share a bucket with another value, the band becomes a
     * histogram. The result depends on the width, and is cached per width.
     */
    function chooseDisplay (dim, x0, x1) {
      if (dim.fixedDisplay) {
        dim.display = dim.fixedDisplay
        return
      }
      const width = Math.round(x1 - x0)
      if (dim.crowding && dim.crowding.width === width) {
        dim.display = dim.crowding.display
        return
      }
      const scale = makeScale(dim, 0, width)
      const buckets = new Set(dim.present.map(v => Math.floor(scale(v) / CROWDED_PX)))
      const crowded = dim.present.length > 1 ? 1 - buckets.size / dim.present.length : 0
      dim.display = crowded >= REPEATED_SHARE ? 'histogram' : 'axis'
      dim.crowding = { width, crowded, display: dim.display }
    }

    function layout () {
      const width = state.width
      const side = width >= G.sideLabelMinWidth
      const x0 = G.marginX + (side ? G.sideLabelW : 0)
      const x1 = width - G.marginX
      const rows = []
      let y = G.top
      state.order.forEach((key, index) => {
        const dim = state.dims.get(key)
        const depth = otherDepth(dim)
        const row = { key, dim, index, top: y, side, labelIndent: depth * (side ? G.otherLabelIndent : G.otherIndent) }
        row.bandTop = y + (side ? 0 : G.labelH)
        if (dim.type === 'categorical') {
          row.bandBottom = row.bandTop + G.catH
          row.portTop = y
          row.portBottom = row.bandBottom
          // Breakdowns of "Other" are indented, keeping a minimum width.
          layoutSegments(row, Math.min(x0 + depth * G.otherIndent, x0 + (x1 - x0) / 2), x1)
        } else {
          row.x0 = x0
          row.x1 = dim.hasMissing ? x1 - G.naW - G.naGap : x1
          if (dim.type !== 'geo') chooseDisplay(dim, row.x0, row.x1)
          const mapH = Math.round(Math.min(160, Math.max(80, (x1 - x0) * 0.2)))
          row.bandBottom = row.bandTop + (dim.type === 'geo' ? mapH : dim.display === 'histogram' ? G.histH : G.rugH)
          row.portTop = y
          row.portBottom = row.bandBottom + G.axisH
          row.naX0 = x1 - G.naW
          row.naX1 = x1
          if (dim.type === 'geo') {
            layoutGeo(row)
          } else {
            row.scale = makeScale(dim, row.x0, row.x1)
            row.posOf = v => row.scale(v)
            row.exact = dim.display === 'axis'
            layoutHistogram(row)
          }
        }
        row.height = row.portBottom - y
        rows.push(row)
        y = row.portBottom + G.gap
      })
      const height = rows.length ? rows[rows.length - 1].portBottom + G.bottom : 40
      return { rows, height, x0, x1 }
    }

    /*
     * Bins, bar heights and axis ticks of a number or date row. In a
     * histogram, items are spread across the width of their bin (see
     * placeItems), so connections arrive on the bar they are counted in
     * rather than on its left edge. Whole numbers get one bar per number (or
     * per run of numbers), centred on it. Plain axes use the bins only to
     * group items. Every value of an item counts, so items with several
     * values count several times, as categories do.
     */
    function layoutHistogram (row) {
      const dim = row.dim
      const width = row.x1 - row.x0
      let bins
      if (dim.integer && dim.display === 'histogram' && dim.scale !== 'symlog') {
        const lo = Math.ceil(dim.extent[0])
        const k = Math.floor(dim.extent[1]) - lo + 1
        const step = Math.ceil(k / Math.max(1, Math.floor(width / 6)))
        bins = Math.ceil(k / step)
        row.scale.domain([lo - 0.5, lo - 0.5 + bins * step])
        row.binOf = v => Math.min(bins - 1, Math.max(0, Math.floor((v - lo) / step)))
      } else {
        bins = Math.max(8, Math.floor(width / 8))
        row.binOf = v => Math.min(bins - 1, Math.max(0, Math.floor((row.scale(v) - row.x0) / (width / bins))))
      }
      row.bins = bins
      row.binW = width / bins
      row.binTotal = new Array(bins).fill(0)
      for (const vs of dim.valuesOf) for (const v of vs) row.binTotal[row.binOf(v)]++
      const maxCount = Math.max(1, ...row.binTotal)
      row.barH = c => (G.histH * c) / maxCount
      // Axis ticks, and the x ranges their labels cover (connections from
      // below stop short of the axis there).
      const maxTicks = Math.max(2, Math.floor(width / 90))
      if (dim.scale === 'symlog') {
        row.tickValues = symlogTicks(row.scale, maxTicks)
        row.tickFormat = d3.format('~s')
      } else if (dim.integer) {
        row.tickValues = row.scale.ticks(maxTicks).filter(Number.isInteger)
        row.tickFormat = isPlain(row.dim) ? formatPlain : d3.format(',d')
      } else {
        row.tickValues = row.scale.ticks(maxTicks)
        row.tickFormat = row.scale.tickFormat(maxTicks)
      }
      measure.font = '11px system-ui, sans-serif'
      row.tickLabels = row.tickValues.map(t => {
        const x = row.scale(t)
        const half = measure.measureText(row.tickFormat(t)).width / 2 + 3
        return [x - half, x + half]
      })
      row.underLabel = x => row.tickLabels.some(([a, b]) => x >= a && x <= b)
    }

    /*
     * A geographic band: the earth unrolled into a strip (equirectangular,
     * from GEO_TOP to GEO_BOTTOM, squeezed vertically), centred on
     * row.center. The strip wraps around: scrolling it moves the cut, and
     * every location is at x = its longitude east of the left edge.
     */
    function layoutGeo (row) {
      const dim = row.dim
      const width = row.x1 - row.x0
      const h = row.bandBottom - row.bandTop
      state.geoWidth.set(row.key, width)
      row.center = state.geoCenter.has(row.key) ? state.geoCenter.get(row.key) : dim.center
      const left = row.center - 180
      row.posOf = l => row.x0 + (mod(l[0] - left, 360) / 360) * width
      row.lonAt = x => wrapLon(left + ((x - row.x0) / width) * 360)
      row.latY = lat => row.bandTop + ((GEO_TOP - Math.max(GEO_BOTTOM, Math.min(GEO_TOP, lat))) / (GEO_TOP - GEO_BOTTOM)) * h
      row.latAt = y => GEO_TOP - ((y - row.bandTop) / h) * (GEO_TOP - GEO_BOTTOM)
      row.exact = true
      layoutProjection(row, width, h)
      const bins = Math.max(8, Math.floor(width / 8))
      row.bins = bins
      row.binW = width / bins
      row.binOf = l => Math.min(bins - 1, Math.max(0, Math.floor((row.posOf(l) - row.x0) / row.binW)))
      // Meridians with labels in the strip below the map, at least 60 px apart.
      const step = [30, 45, 60, 90].find(d => (d / 360) * width >= 60) || 180
      row.meridians = d3.range(-180, 180, step)
        .map(lon => ({ lon, x: row.posOf([lon, 0]) }))
        .filter(m => m.x > row.x0 + 14 && m.x < row.x1 - 14)
      row.underLabel = () => false
    }

    /*
     * Where points lie inside a map. The edges of the band are always linear
     * in longitude (posOf), so connections, bins and ribbons do not depend on
     * the projection. Inside:
     *
     * - 'equirectangular': x is the longitude too, so a point is straight
     *   below where its connection meets the edge.
     * - 'equalEarth' (Šavrič, Patterson and Jenny 2018): equal-area, with
     *   meridians that curve towards the centre, so high latitudes are not
     *   stretched sideways. The map becomes a lens, scaled so that the equator
     *   spans the band; a drop runs from the connection's x at the edge into
     *   its meridian and follows it to the point.
     *
     * pointOf(l): [x, y] of a location; dropPath(l, fromTop, toBottom, dy):
     * the line from the connected edges to it (dy: subtracted from y);
     * lonAtPoint(x, y) and lonScale(lat) (px per degree) for box filters.
     */
    function layoutProjection (row, width, h) {
      const clampLat = lat => Math.max(GEO_BOTTOM, Math.min(GEO_TOP, lat))
      const rel = lon => mod(lon - row.center + 180, 360) - 180
      row.projection = state.projection.get(row.key) || row.dim.projection
      if (row.projection === 'equalEarth') {
        const p = d3.geoEqualEarth().scale(1).translate([0, 0])
        const half = p([180, 0])[0]
        const yTop = p([0, GEO_TOP])[1]
        const yBottom = p([0, GEO_BOTTOM])[1]
        const kx = width / 2 / half
        const ky = h / (yBottom - yTop)
        const cx = row.x0 + width / 2
        row.mapTransform = { kx, ky, tx: cx, ty: row.bandTop - yTop * ky }
        row.pointOf = l => {
          const [x, y] = p([rel(l[0]), clampLat(l[1])])
          return [cx + x * kx, row.bandTop + (y - yTop) * ky]
        }
        row.latY = lat => row.bandTop + (p([0, clampLat(lat)])[1] - yTop) * ky
        row.latAt = y => p.invert([0, (y - row.bandTop) / ky + yTop])[1]
        row.lonAtPoint = (x, y) => {
          const q = p.invert([(x - cx) / kx, Math.min(yBottom, Math.max(yTop, (y - row.bandTop) / ky + yTop))])
          return wrapLon(row.center + Math.max(-180, Math.min(180, q ? q[0] : 0)))
        }
        row.lonScale = lat => (p([90, clampLat(lat)])[0] * kx) / 90
        // From the edge's x into the meridian, then along it: the offset from
        // the meridian fades out smoothly along the way.
        const run = (l, fromLat, dy) => {
          const edgeX = row.posOf(l)
          const lat = clampLat(l[1])
          const x0 = row.pointOf([l[0], fromLat])[0]
          const steps = 16
          const pts = []
          for (let k = 0; k <= steps; k++) {
            const t = k / steps
            const [x, y] = row.pointOf([l[0], fromLat + (lat - fromLat) * t])
            const w = 1 - t * t * (3 - 2 * t)
            pts.push(`${(x + (edgeX - x0) * w).toFixed(1)},${(y - dy).toFixed(1)}`)
          }
          return 'M' + pts.join('L')
        }
        row.dropPath = (l, fromTop, toBottom, dy = 0) =>
          (fromTop ? run(l, GEO_TOP, dy) : '') + (toBottom ? run(l, GEO_BOTTOM, dy) : '')
      } else {
        const kx = width / (2 * Math.PI)
        const ky = h / (((GEO_TOP - GEO_BOTTOM) * Math.PI) / 180)
        row.mapTransform = { kx, ky, tx: row.x0 + width / 2, ty: row.latY(0) }
        row.pointOf = l => [row.posOf(l), row.latY(l[1])]
        row.lonAtPoint = x => row.lonAt(x)
        row.lonScale = () => width / 360
        row.dropPath = (l, fromTop, toBottom, dy = 0) => {
          const [x, y] = row.pointOf(l)
          return `M${x},${(fromTop ? row.bandTop : y) - dy}V${(toBottom ? row.bandBottom : y) - dy}`
        }
      }
    }

    function layoutSegments (row, x0, x1) {
      row.x0 = x0
      row.x1 = x1
      const dim = row.dim
      const usable = x1 - x0 - G.segPad * (dim.segments.length - 1)
      let x = x0
      row.segments = (state.segmentOrders.get(row.key) || dim.segments).map(seg => {
        const count = dim.segmentCount.get(seg) || 0
        const w = (usable * count) / Math.max(dim.memberships, 1)
        const s = { seg, count, x0: x, x1: x + w }
        x += w + G.segPad
        return s
      })
      row.segmentByKey = new Map(row.segments.map(s => [s.seg, s]))
      row.segPos = new Map(row.segments.map((s, k) => [s.seg, k]))
    }

    // ------------------------------------------------------ segment order --
    /*
     * Order the segments of every categorical band so that connections cross
     * as little as possible. Two connections a→p and b→q cross when a is left
     * of b but p right of q; the cost of a crossing is the product of their
     * item counts. Runs of adjacent categorical bands are ordered together.
     *
     * A number or date band next to a run is an anchor: its order is fixed by
     * the values. Inside a segment, items are already sorted by their position
     * in the neighbouring band, so connections from one segment never cross
     * each other, and placing segment a before b towards a number band costs
     * the weighted number of pairs (x in a, y in b) with x > y: the
     * Mann–Whitney U statistic of the two distributions (missing values count
     * as largest, since the n/a box is at the right end). The categories then
     * run from low to high values.
     *
     * With its neighbours fixed, the order of one band is a linear ordering
     * problem (every cost is a sum over pairs of segments), solved exactly by
     * dynamic programming over subsets of segments for up to EXACT_SEGMENTS
     * of them, so a single band next to a number band gets the optimal order.
     * A run of several categorical bands repeats these exact steps, band by
     * band, until the total stops falling, from several starting orders. A
     * band with more segments falls back to barycenter sweeps and moving
     * single segments while that reduces the cost.
     *
     * Orders depend only on the items, not on filters, so the view stays
     * stable while filtering. Only recomputed when the active dimensions or
     * their order change, or a map next to a categorical band is scrolled.
     *
     * Maps anchor by longitude, from the left edge of the strip: scrolling
     * moves the cut, so the order is recomputed when scrolling ends (not
     * during it, so segments do not jump under the pointer).
     */
    const centerOf = key => (state.geoCenter.has(key) ? state.geoCenter.get(key) : state.dims.get(key).center)
    function updateSegmentOrders () {
      if (state.panning && state.segmentOrdersFor) return
      const centers = state.order.filter(k => state.dims.get(k).type === 'geo').map(k => `${k}:${centerOf(k)}`)
      const signature = `${state.segmentOrder}|${state.order.join()}|${centers.join()}`
      if (signature === state.segmentOrdersFor) return
      state.segmentOrdersFor = signature
      state.segmentOrders = new Map()
      if (state.segmentOrder !== 'crossings') return
      const dims = state.order.map(key => state.dims.get(key))
      const isAnchor = dim => dim && (dim.type === 'number' || dim.type === 'date' || dim.type === 'geo')
      let run = []
      dims.concat([null]).forEach((dim, k) => {
        if (dim && dim.type === 'categorical') {
          run.push(dim)
          return
        }
        if (run.length) {
          const top = dims[k - run.length - 1]
          const anchors = { top: isAnchor(top) ? top : null, bottom: isAnchor(dim) ? dim : null }
          if (run.length > 1 || anchors.top || anchors.bottom) {
            optimizeRun(run, anchors).forEach((order, l) => state.segmentOrders.set(run[l].key, order))
          }
        }
        run = []
      })
    }

    /*
     * Pairwise costs of an order: cost[a * S + b] is what placing segment a
     * before segment b costs, given entries {s, v, w}: a connection of weight
     * w from segment s to position v in a fixed neighbour. It is the weight of
     * the pairs of connections from a and b with v_a > v_b (equal positions
     * do not cross).
     */
    function orderCosts (entries, S) {
      const cost = new Float64Array(S * S)
      entries.sort((p, q) => (p.v < q.v ? -1 : p.v > q.v ? 1 : 0))
      const below = new Float64Array(S) // weight per segment at smaller positions
      for (let x = 0; x < entries.length;) {
        let y = x
        while (y < entries.length && entries[y].v === entries[x].v) y++
        for (let z = x; z < y; z++) {
          const { s, w } = entries[z]
          for (let b = 0; b < S; b++) cost[s * S + b] += w * below[b]
        }
        for (let z = x; z < y; z++) below[entries[z].s] += entries[z].w
        x = y
      }
      return cost
    }

    // Costs towards a number, date or map band (the U statistics): an item
    // with k categories and m values adds k × m connections of weight
    // 1/(k·m). On a map, the value is the longitude east of the strip's left edge.
    function anchorCosts (dim, anchor) {
      const entries = []
      const left = anchor.type === 'geo' ? centerOf(anchor.key) - 180 : 0
      const position = anchor.type === 'geo' ? l => mod(l[0] - left, 360) : v => +v
      for (let i = 0; i < state.items.length; i++) {
        const segs = dim.setsOf[i]
        const vs = anchor.valuesOf[i]
        const values = vs.length ? vs.map(position) : [Infinity]
        const w = 1 / (segs.length * values.length)
        for (const seg of segs) {
          const s = dim.segmentIndex.get(seg)
          for (const v of values) entries.push({ s, v, w })
        }
      }
      return orderCosts(entries, dim.segments.length)
    }

    // The cheapest order of the segments `movable` (indices) under pairwise
    // costs: f(set) = min over its last segment v of f(set without v) +
    // the costs of everything in it before v.
    function exactOrder (movable, cost, S) {
      const k = movable.length
      const full = (1 << k) - 1
      // before[v][mask]: the cost of the segments in mask placed before v.
      const before = movable.map(v => {
        const c = new Float64Array(full + 1)
        for (let mask = 1; mask <= full; mask++) {
          const low = 31 - Math.clz32(mask & -mask)
          c[mask] = c[mask & (mask - 1)] + cost[movable[low] * S + v]
        }
        return c
      })
      const f = new Float64Array(full + 1).fill(Infinity)
      const last = new Int8Array(full + 1)
      f[0] = 0
      for (let mask = 1; mask <= full; mask++) {
        for (let j = 0; j < k; j++) {
          if (!(mask & (1 << j))) continue
          const rest = mask & ~(1 << j)
          const c = f[rest] + before[j][rest]
          if (c < f[mask] - 1e-9) {
            f[mask] = c
            last[mask] = j
          }
        }
      }
      const order = []
      for (let mask = full; mask; mask &= ~(1 << last[mask])) order.push(movable[last[mask]])
      return order.reverse()
    }

    function optimizeRun (dims, anchors = {}) {
      const L = dims.length
      const n = state.items.length
      const isFixed = seg => seg === PLOTS_OTHER || seg === PLOTS_MISSING
      // Weighted edges between band l and l + 1, by segment index:
      // an item with k segments above and m below adds 1/(k·m) per pair.
      const edges = []
      for (let l = 0; l < L - 1; l++) {
        const A = dims[l]
        const B = dims[l + 1]
        const w = new Map()
        for (let i = 0; i < n; i++) {
          const as = A.setsOf[i]
          const bs = B.setsOf[i]
          const f = 1 / (as.length * bs.length)
          for (const a of as) {
            for (const b of bs) {
              const key = A.segmentIndex.get(a) * 1000 + B.segmentIndex.get(b)
              w.set(key, (w.get(key) || 0) + f)
            }
          }
        }
        edges.push([...w].map(([key, weight]) => ({ a: Math.floor(key / 1000), b: key % 1000, w: weight })))
      }
      // Fixed costs towards the anchors, per band (null without one).
      const fixedCosts = dims.map((dim, l) => {
        const parts = [l === 0 && anchors.top, l === L - 1 && anchors.bottom].filter(Boolean).map(a => anchorCosts(dim, a))
        if (!parts.length) return null
        return parts.reduce((sum, c) => sum.map((x, k) => x + c[k]))
      })
      // Current orders (arrays of segment indices) and rank lookups.
      const orders = dims.map(dim => dim.segments.map((_, k) => k))
      const ranks = orders.map(o => { const r = new Int32Array(o.length); o.forEach((s, k) => { r[s] = k }); return r })
      const setOrder = (l, o) => { orders[l] = o; o.forEach((s, k) => { ranks[l][s] = k }) }
      const movableOf = l => orders[l].filter(s => !isFixed(dims[l].segments[s]))
      const fixedOf = l => orders[l].filter(s => isFixed(dims[l].segments[s]))
      const exact = dims.map((dim, l) => movableOf(l).length <= EXACT_SEGMENTS)

      function crossings (l) {
        const ra = ranks[l]
        const rb = ranks[l + 1]
        const es = edges[l].map(e => [ra[e.a], rb[e.b], e.w]).sort((p, q) => p[0] - q[0] || p[1] - q[1])
        let c = 0
        for (let x = 0; x < es.length; x++) {
          for (let y = x + 1; y < es.length; y++) {
            if (es[y][0] > es[x][0] && es[y][1] < es[x][1]) c += es[x][2] * es[y][2]
          }
        }
        return c
      }
      // Crossings towards the anchors of band l, in its current order.
      function anchorCrossings (l) {
        const cost = fixedCosts[l]
        if (!cost) return 0
        const S = dims[l].segments.length
        const o = orders[l]
        let c = 0
        for (let x = 0; x < o.length; x++) for (let y = x + 1; y < o.length; y++) c += cost[o[x] * S + o[y]]
        return c
      }
      const total = () => d3.sum(d3.range(L - 1), crossings) + d3.sum(d3.range(L), anchorCrossings)
      const localCost = l => (l > 0 ? crossings(l - 1) : 0) + (l < L - 1 ? crossings(l) : 0) + anchorCrossings(l)

      // The optimal order of band l with its neighbours (and anchors) fixed.
      function solve (l) {
        const S = dims[l].segments.length
        const entries = []
        if (l > 0) for (const e of edges[l - 1]) entries.push({ s: e.b, v: ranks[l - 1][e.a], w: e.w })
        if (l < L - 1) for (const e of edges[l]) entries.push({ s: e.a, v: ranks[l + 1][e.b], w: e.w })
        const cost = orderCosts(entries, S)
        if (fixedCosts[l]) fixedCosts[l].forEach((x, k) => { cost[k] += x })
        setOrder(l, exactOrder(movableOf(l), cost, S).concat(fixedOf(l)))
      }

      // Centre of every segment along its band, in units of memberships.
      function centres (l) {
        const dim = dims[l]
        const c = new Float64Array(dim.segments.length)
        let x = 0
        orders[l].forEach(s => {
          const w = dim.segmentCount.get(dim.segments[s]) || 0
          c[s] = (x + w / 2) / Math.max(dim.memberships, 1)
          x += w
        })
        return c
      }
      // Reorder the movable segments of band l by the barycenter of their
      // partners in band `other` (l - 1 or l + 1).
      function barycenter (l, other) {
        if (other < 0 || other >= L) return
        const c = centres(other)
        const own = centres(l)
        const es = other < l ? edges[other] : edges[l]
        const sum = new Float64Array(own.length)
        const wsum = new Float64Array(own.length)
        for (const e of es) {
          const [mine, theirs] = other < l ? [e.b, e.a] : [e.a, e.b]
          sum[mine] += e.w * c[theirs]
          wsum[mine] += e.w
        }
        const key = s => (wsum[s] ? sum[s] / wsum[s] : own[s])
        setOrder(l, movableOf(l).sort((p, q) => key(p) - key(q) || ranks[l][p] - ranks[l][q]).concat(fixedOf(l)))
      }
      const step = (l, other) => (exact[l] ? solve(l) : barycenter(l, other))

      // Local search: exact steps for small bands; for large ones, move
      // single segments to other places (which includes swapping
      // neighbours) while that lowers the cost.
      function improve () {
        for (let round = 0, improved = true; improved && round < 30; round++) {
          improved = false
          for (let l = 0; l < L; l++) {
            let cost = localCost(l)
            if (exact[l]) {
              const old = orders[l]
              solve(l)
              const c = localCost(l)
              if (c < cost - 1e-9) improved = true
              else setOrder(l, old)
              continue
            }
            const m = movableOf(l).length
            for (let x = 0; x < m; x++) {
              for (let y = 0; y < m; y++) {
                if (x === y) continue
                const old = orders[l]
                const o = old.slice()
                o.splice(y, 0, o.splice(x, 1)[0])
                setOrder(l, o)
                const c = localCost(l)
                if (c < cost - 1e-9) {
                  cost = c
                  improved = true
                } else {
                  setOrder(l, old)
                }
              }
            }
          }
        }
      }

      // Several starts (the size order, then seeded random orders, so the
      // result is deterministic); each runs sweeps, keeps the best sweep and
      // polishes it. The best result over all starts wins. A single band
      // solved exactly needs one start.
      const random = d3.randomLcg(0.42)
      const initial = orders.map(o => o.slice())
      const starts = L === 1 && exact[0] ? 1 : 12
      let best = Infinity
      let bestOrders = initial
      for (let start = 0; start < starts && best > 0; start++) {
        initial.forEach((o, l) => {
          if (start === 0) return setOrder(l, o.slice())
          const segs = dims[l].segments
          const movable = d3.shuffler(random)(o.filter(s => !isFixed(segs[s])))
          setOrder(l, movable.concat(o.filter(s => isFixed(segs[s]))))
        })
        let runBest = total()
        let runOrders = orders.map(o => o.slice())
        for (let sweep = 0; sweep < 8 && runBest > 0; sweep++) {
          for (let l = 0; l < L; l++) step(l, l - 1)
          for (let l = L - 1; l >= 0; l--) step(l, l + 1)
          const t = total()
          if (t < runBest - 1e-9) {
            runBest = t
            runOrders = orders.map(o => o.slice())
          }
        }
        runOrders.forEach((o, l) => setOrder(l, o))
        improve()
        const t = total()
        if (t < best - 1e-9) {
          best = t
          bestOrders = orders.map(o => o.slice())
        }
      }
      bestOrders.forEach((o, l) => setOrder(l, o))
      return orders.map((o, l) => o.map(s => dims[l].segments[s]))
    }

    // ----------------------------------------------------------------- modes --
    /*
     * How each pair of neighbouring bands is connected: the design, or with
     * 'adaptive', chosen per pair from the density of its connections (one
     * per item and pair of its categories or values) per pixel of width:
     * lines (ribbons between categorical bands) while they are sparse,
     * bundled lines in between, ribbons when they are dense. A narrow view
     * therefore aggregates earlier than a wide one.
     */
    function pairModes (rows, width) {
      const n = state.items.length
      const ports = (row, i) => (row.dim.type === 'categorical' ? row.dim.setsOf[i].length : Math.max(1, row.dim.valuesOf[i].length))
      return rows.slice(1).map((lower, k) => {
        const upper = rows[k]
        if (state.design !== 'adaptive') return { mode: state.design, density: null }
        let lines = 0
        for (let i = 0; i < n; i++) lines += ports(upper, i) * ports(lower, i)
        const density = lines / Math.max(1, width)
        if (upper.dim.type === 'categorical' && lower.dim.type === 'categorical') return { mode: 'hybrid', density }
        const mode = density >= config.adaptive.aggregate ? 'ribbons' : density >= config.adaptive.bundle ? 'bundled' : 'hybrid'
        return { mode, density }
      })
    }

    // ----------------------------------------------------------------- ports --
    /*
     * Where every item sits in every band (as in alluvial diagrams). By
     * default an item has one position per band, used on both of its edges,
     * so connections run straight through a segment instead of re-sorting
     * inside it.
     *
     * Adjacent categorical bands form a run. Within a run an item follows one
     * path per combination of its categories (one path for single-valued
     * data). In a segment every member item gets the same slot width, split
     * evenly between its paths through that segment, and between its colours:
     * on a path through the colouring band the colour is the path's category
     * there; elsewhere an item in k colouring categories is split into k
     * pieces of 1/k. Pieces are sorted by selection (and colour, in the band
     * that defines the colours, matching the stacked fill), then by their
     * position in the other bands, nearest first (above before below), then
     * by colour. Correlated flows therefore stay together and merge into wide
     * ribbons.
     *
     * In a number, date or map band, an item has one entry per value
     * (several for sets of numbers). Entries are spread across the bar of
     * their bin, or sit at their exact value on a plain axis. Connections to
     * these bands are grey (see connectionShapes), so entries are not split
     * by colour; selected entries come first.
     *
     * Where a band borders a pair drawn as ribbons only, its edges are laid
     * out separately: the top edge sorted by the bands above first and the
     * bottom edge by those below (and by colour first in categorical bands),
     * and number axes are divided into a few coarse ranges, so that each pair
     * of groups forms one ribbon per colour (per selection, if grey).
     *
     * Categorical rows get row.place (Map "i|path|colour" -> [x0, x1] on the
     * top edge) and row.pieces[i] (the item's pieces {seg, path, key, c, iv,
     * ivBottom}, left to right on the bottom edge). Numeric rows get
     * row.entries[i] (the item's entries {j, v, group, x, slot}, where group,
     * x and slot hold one value per edge, slot[edge] being the entry's
     * interval), and row.groupW per edge.
     */
    function placeItems (rows, colors) {
      const n = state.items.length
      const SEP = '\u0001'

      // Runs of adjacent categorical rows.
      let run = null
      rows.forEach(row => {
        if (row.dim.type !== 'categorical') {
          run = null
          return
        }
        if (!run) run = []
        row.run = run
        row.runIndex = run.length
        run.push(row)
      })

      const coarseEdge = (row, edge) => (edge === 'top' ? row.modeTop : row.modeBottom) === 'ribbons'
      rows.forEach(row => { row.split = coarseEdge(row, 'top') || coarseEdge(row, 'bottom') })

      // Groups of numeric rows, per edge: the bins, or a few coarse ranges of
      // the axis next to ribbons only.
      rows.filter(r => r.dim.type !== 'categorical').forEach(row => {
        const width = row.x1 - row.x0
        const coarse = Math.max(2, Math.round(width / 80))
        row.groupW = {}
        for (const edge of ['top', 'bottom']) row.groupW[edge] = coarseEdge(row, edge) ? width / coarse : row.binW
        row.groupOf = (v, edge) => {
          if (v === null) return -1
          if (!coarseEdge(row, edge)) return row.binOf(v)
          return Math.min(coarse - 1, Math.max(0, Math.floor((row.posOf(v) - row.x0) / row.groupW[edge])))
        }
      })

      // Paths of each item through its run: one segment per run row.
      const pathsCache = new Map()
      function pathsOf (run, i) {
        const key = `${run[0].key}|${i}`
        if (!pathsCache.has(key)) {
          let paths = [[]]
          for (const r of run) paths = paths.flatMap(p => r.dim.setsOf[i].map(seg => p.concat([seg])))
          pathsCache.set(key, paths)
        }
        return pathsCache.get(key)
      }

      // Other rows by distance (above first, or below first): the sort
      // priority within a row.
      const zigzag = (row, belowFirst) => {
        const k = rows.indexOf(row)
        const out = []
        for (let d = 1; d < rows.length; d++) {
          if (!belowFirst && k - d >= 0) out.push(rows[k - d])
          if (k + d < rows.length) out.push(rows[k + d])
          if (belowFirst && k - d >= 0) out.push(rows[k - d])
        }
        return out
      }
      // Position of item i (on `path`, if in the same run) in another row:
      // its segment, its smallest value, or (sorting next to ribbons only)
      // its coarse range on the other row's edge that faces this row.
      function keyIn (other, i, run, path, self) {
        if (other.dim.type === 'categorical') {
          if (other.run === run) return other.segPos.get(path[other.runIndex])
          return d3.min(other.dim.setsOf[i], seg => other.segPos.get(seg))
        }
        const v = other.dim.values[i]
        if (v === null) return Infinity
        const edge = other.index > self.index ? 'top' : 'bottom'
        if (self.split && coarseEdge(other, edge)) return other.groupOf(v, edge)
        return other.dim.type === 'geo' ? other.posOf(v) : v
      }
      // Colour key as drawn: selected pieces in their colour, context as -1.
      const ecOf = (i, c) => (state.selected[i] ? c : -1)
      function compare (a, b, byColour, keys = 'keys') {
        const d = state.selected[b.i] - state.selected[a.i] || (byColour ? a.ec - b.ec : 0)
        if (d) return d
        for (let k = 0; k < a[keys].length; k++) {
          const e = a[keys][k] - b[keys][k]
          if (e) return e
        }
        return a.ec - b.ec || a.i - b.i || (a.j || 0) - (b.j || 0)
      }

      rows.forEach(row => {
        const others = zigzag(row)
        const below = row.split ? zigzag(row, true) : null
        const byColour = row.split || row.key === state.colorBy
        if (row.dim.type === 'categorical') {
          const colourIndex = row.run.findIndex(r => r.key === state.colorBy)
          const colourDim = colourIndex >= 0 ? row.run[colourIndex].dim : null
          const pieces = new Map(row.dim.segments.map(seg => [seg, []]))
          for (let i = 0; i < n; i++) {
            const paths = pathsOf(row.run, i)
            const perSeg = paths.length / row.dim.setsOf[i].length
            for (const path of paths) {
              const cs = colourDim ? [colourDim.segmentIndex.get(path[colourIndex])] : colors.shares[i]
              const keys = others.map(o => keyIn(o, i, row.run, path, row))
              const keysBelow = below ? below.map(o => keyIn(o, i, row.run, path, row)) : keys
              for (const c of cs) {
                pieces.get(path[row.runIndex]).push({ i, path, c, ec: ecOf(i, c), frac: 1 / (perSeg * cs.length), keys, keysBelow })
              }
            }
          }
          row.place = new Map() // top edge
          row.pieces = Array.from({ length: n }, () => [])
          for (const s of row.segments) {
            const w = (s.x1 - s.x0) / Math.max(s.count, 1)
            const list = pieces.get(s.seg)
            const lay = keys => {
              let x = s.x0
              const ivs = new Map()
              list.slice().sort((a, b) => compare(a, b, byColour, keys)).forEach(p => {
                ivs.set(p, [x, x + w * p.frac])
                x += w * p.frac
              })
              return ivs
            }
            const top = lay('keys')
            const bottom = below ? lay('keysBelow') : top
            for (const p of list) {
              const key = `${p.path.join(SEP)}|${p.c}`
              row.place.set(`${p.i}|${key}`, top.get(p))
              row.pieces[p.i].push({ seg: s.seg, path: p.path, key, c: p.c, iv: top.get(p), ivBottom: bottom.get(p) })
            }
          }
          row.pieces.forEach(ps => ps.sort((a, b) => a.ivBottom[0] - b.ivBottom[0]))
          row.pathsOf = i => pathsOf(row.run, i)
          row.pathKey = path => path.join(SEP)
          return
        }

        // Numbers, dates and locations: one entry per value (or one n/a
        // entry). Locations also have a y: where their point is on the map.
        const axis = row.exact
        row.entries = Array.from({ length: n }, () => [])
        const all = []
        for (let i = 0; i < n; i++) {
          const keys = others.map(o => keyIn(o, i, null, null, row))
          const keysBelow = below ? below.map(o => keyIn(o, i, null, null, row)) : keys
          const vs = row.dim.valuesOf[i].length ? row.dim.valuesOf[i] : [null]
          vs.forEach((v, j) => {
            const e = { i, j, v, ec: ecOf(i, NEUTRAL), keys, keysBelow, group: {}, x: {}, slot: {} }
            if (row.dim.type === 'geo' && v !== null) e.y = row.latY(v[1])
            row.entries[i].push(e)
            all.push(e)
          })
        }
        for (const edge of ['top', 'bottom']) {
          if (edge === 'bottom' && !below) {
            for (const e of all) {
              e.group.bottom = e.group.top
              e.x.bottom = e.x.top
              e.slot.bottom = e.slot.top
            }
            break
          }
          const keys = edge === 'top' ? 'keys' : 'keysBelow'
          const coarse = coarseEdge(row, edge)
          const groups = new Map()
          for (const e of all) {
            const g = row.groupOf(e.v, edge)
            e.group[edge] = g
            if (!groups.has(g)) groups.set(g, [])
            groups.get(g).push(e)
          }
          for (const [g, list] of groups) {
            const x0 = g < 0 ? row.naX0 : row.x0 + g * row.groupW[edge] + 0.5
            const width = g < 0 ? row.naX1 - row.naX0 : Math.max(1, row.groupW[edge] - 1)
            const unit = width / list.length // every entry is one membership
            // Next to ribbons only, entries on a plain axis get a sliver of
            // their range too, so that ribbons have a width.
            list.sort((a, b) => compare(a, b, false, keys)).forEach((e, k) => {
              const exact = axis && e.v !== null
              const iv = exact && !coarse ? [row.posOf(e.v), row.posOf(e.v)] : [x0 + k * unit, x0 + (k + 1) * unit]
              e.slot[edge] = iv
              e.x[edge] = exact ? row.posOf(e.v) : (iv[0] + iv[1]) / 2
            })
          }
        }
        row.entries.forEach(es => es.sort((a, b) => a.x.top - b.x.top))
      })
    }

    // ----------------------------------------------------------- connections --
    /*
     * The connections between two neighbouring bands, as shapes to draw.
     *
     * First, every item is connected piece by piece, so that each piece of a
     * slot is used exactly once on both ends: between categorical bands of a
     * run, path by path; otherwise, each of the item's k pieces or values
     * above to each of its m pieces or values below, every connection taking
     * 1/m of its piece above and 1/k of its piece below (within the colour of
     * the connection). An item with the values [1.2, 3.3] is therefore
     * connected to both, and its lines split.
     *
     * Then, depending on the pair's mode, connections that share their
     * groups (segments, or ranges of an axis), colour and selection are
     * merged into ribbons, or drawn as one line per item, pair of pieces or
     * values, and colour, optionally bundled.
     *
     * Only connections between two categorical bands are coloured (parallel
     * sets). Connections to a number, date or map band are grey, as in
     * parallel coordinates: colour would hide the patterns of the lines (and
     * the band itself shows the colours).
     */
    function connectionShapes (upper, lower, colors, mode) {
      const yA = upper.portBottom
      const yB = lower.portTop
      const ym = (yA + yB) / 2
      const n = state.items.length
      const pairKey = `${upper.key}>${lower.key}`
      const isCat = row => row.dim.type === 'categorical'
      const groupKey = g => (g < 0 ? PLOTS_MISSING : g)
      const asRibbons = mode === 'ribbons' || (mode !== 'lines' && isCat(upper) && isCat(lower))
      const neutral = !isCat(upper) || !isCat(lower)

      // Item by item, piece by piece. `pa`/`pb` identify the piece (segment)
      // or value (its index) at each end, `ea`/`eb` the numeric entries.
      const conns = []
      const split = (iv, k, m) => {
        const w = (iv[1] - iv[0]) / m
        return [iv[0] + k * w, iv[0] + (k + 1) * w]
      }
      for (let i = 0; i < n; i++) {
        if (isCat(upper) && isCat(lower)) {
          for (const p of upper.pieces[i]) {
            conns.push({ i, c: p.c, ga: p.seg, gb: p.path[lower.runIndex], pa: p.seg, pb: p.path[lower.runIndex], a: p.ivBottom, b: lower.place.get(`${i}|${p.key}`) })
          }
        } else if (isCat(upper)) {
          // Grey: the item's pieces (one per colour and path) share its slot.
          const ps = upper.pieces[i]
          const es = lower.entries[i]
          ps.forEach((p, k) => es.forEach((e, m) => conns.push({
            i, c: NEUTRAL, ga: p.seg, gb: groupKey(e.group.top), pa: p.seg, pb: e.j, eb: e,
            a: split(p.ivBottom, m, es.length),
            b: split(e.slot.top, k, ps.length),
          })))
        } else if (isCat(lower)) {
          const ps = lower.pieces[i].slice().sort((p, q) => p.iv[0] - q.iv[0])
          const es = upper.entries[i].slice().sort((a, b) => a.x.bottom - b.x.bottom)
          ps.forEach((p, k) => es.forEach((e, m) => conns.push({
            i, c: NEUTRAL, ga: groupKey(e.group.bottom), gb: p.seg, pa: e.j, pb: p.seg, ea: e,
            a: split(e.slot.bottom, k, ps.length),
            b: split(p.iv, m, es.length),
          })))
        } else {
          const ea = upper.entries[i].slice().sort((a, b) => a.x.bottom - b.x.bottom)
          const eb = lower.entries[i]
          ea.forEach((qa, ia) => eb.forEach((qb, ib) => conns.push({
            i, c: NEUTRAL, ga: groupKey(qa.group.bottom), gb: groupKey(qb.group.top), pa: qa.j, pb: qb.j, ea: qa, eb: qb,
            a: split(qa.slot.bottom, ib, eb.length),
            b: split(qb.slot.top, ia, ea.length),
          })))
        }
      }

      // Straight extensions into a number band, so connections reach their
      // bar or axis: from below up to the baseline, unless an axis label is
      // in the way; from above down to the baseline, the bars covering their
      // own height and the connection mask fading the rest out above them
      // (see renderConnectionMask). Narrow screens keep the label gap.
      const startY = (g, x) => (!isCat(upper) && g !== PLOTS_MISSING && !upper.underLabel(x) ? upper.bandBottom : yA)
      const endY = !isCat(lower) && lower.side ? lower.bandBottom : yB
      return asRibbons ? ribbonShapes() : lineShapes()

      function repack (end, group, other, otherGroup) {
        // Partner groups in the order of their position on the other edge.
        const partnerX = new Map()
        for (const p of conns) {
          const g = p[otherGroup]
          partnerX.set(g, Math.min(partnerX.has(g) ? partnerX.get(g) : Infinity, p[other][0]))
        }
        for (const list of d3.group(conns, p => `${p[group]}|${p.c}`).values()) {
          let x = d3.min(list, p => p[end][0])
          list.sort((p, q) => partnerX.get(p[otherGroup]) - partnerX.get(q[otherGroup]) ||
            state.selected[q.i] - state.selected[p.i] || p[other][0] - q[other][0] || p.i - q.i)
          for (const p of list) {
            const w = p[end][1] - p[end][0]
            p[end] = [x, x + w]
            x += w
          }
        }
      }

      function ribbonShapes () {
        const pairItems = new Map() // "groupA|groupB" -> Set of items
        for (const p of conns) {
          const pair = `${p.ga}|${p.gb}`
          if (!pairItems.has(pair)) pairItems.set(pair, new Set())
          pairItems.get(pair).add(p.i)
        }
        // Merge pieces that share groups, colour and selection: all of them
        // into one ribbon when they cover one unbroken interval at both ends
        // (their order inside the ribbon does not show), otherwise runs of
        // pieces that are contiguous at both ends.
        const eps = 1e-6
        const unbroken = ivs => {
          const s = ivs.slice().sort((p, q) => p[0] - q[0])
          return s.every((iv, k) => k === 0 || Math.abs(iv[0] - s[k - 1][1]) < eps)
        }
        const ribbons = []
        const colorOf = p => (state.selected[p.i] ? p.c : -1)
        // On number and map edges, items are split into one sliver per
        // partner, and with sets of values the slivers of different items
        // interleave, so few of them are contiguous and ribbons would fall
        // apart into one per connection. Inside a ribbon the order of items
        // does not show, so there the connections are repacked within each
        // block of their group and colour (which they tile exactly), sorted
        // by partner group and selection: same span, contiguous runs. The
        // same holds for a categorical edge facing a number or map band
        // (its slivers interleave just as well); between two categorical
        // bands, slots already keep ribbons whole.
        if (!(isCat(upper) && isCat(lower))) {
          repack('a', 'ga', 'b', 'gb')
          repack('b', 'gb', 'a', 'ga')
        }
        const groups = d3.group(conns, p => `${p.ga}|${p.gb}|${colorOf(p)}`)
        for (const list of groups.values()) {
          const p0 = list[0]
          const base = { ga: p0.ga, gb: p0.gb, color: colorOf(p0), selected: state.selected[p0.i] }
          if (unbroken(list.map(p => p.a)) && unbroken(list.map(p => p.b))) {
            ribbons.push({
              ...base,
              a0: d3.min(list, p => p.a[0]),
              a1: d3.max(list, p => p.a[1]),
              b0: d3.min(list, p => p.b[0]),
              b1: d3.max(list, p => p.b[1]),
              items: new Set(list.map(p => p.i)),
            })
            continue
          }
          list.sort((p, q) => p.a[0] - q.a[0] || p.b[0] - q.b[0])
          let r = null
          for (const p of list) {
            if (r && Math.abs(p.a[0] - r.a1) < eps && Math.abs(p.b[0] - r.b1) < eps) {
              r.a1 = p.a[1]
              r.b1 = p.b[1]
              r.items.add(p.i)
            } else {
              r = { ...base, a0: p.a[0], a1: p.a[1], b0: p.b[0], b1: p.b[1], items: new Set([p.i]) }
              ribbons.push(r)
            }
          }
        }
        ribbons.sort((p, q) => p.a0 - q.a0 || p.b0 - q.b0)
        const seen = new Map()
        return ribbons.map(r => {
          const key = `${r.ga}|${r.gb}|${r.color}`
          const k = seen.get(key) || 0
          seen.set(key, k + 1)
          // The first 16 numbers are the ribbon itself (the checks rely on
          // that); extensions into histograms follow as separate rectangles.
          let d = `M${r.a0},${yA}C${r.a0},${ym} ${r.b0},${ym} ${r.b0},${yB}L${r.b1},${yB}` +
            `C${r.b1},${ym} ${r.a1},${ym} ${r.a1},${yA}Z`
          const y0 = startY(r.ga, (r.a0 + r.a1) / 2)
          if (y0 !== yA) d += `M${r.a0},${y0}L${r.a1},${y0}L${r.a1},${yA}L${r.a0},${yA}Z`
          if (endY !== yB) d += `M${r.b0},${yB}L${r.b1},${yB}L${r.b1},${endY}L${r.b0},${endY}Z`
          return {
            id: `${pairKey}|${key}|${k}`,
            kind: 'ribbon',
            selected: r.selected,
            color: r.color,
            neutral,
            d,
            ends: [(r.a0 + r.a1) / 2, (r.b0 + r.b1) / 2],
            width: Math.max(r.a1 - r.a0, r.b1 - r.b0),
            info: { upper, lower, segA: r.ga, segB: r.gb, count: r.items.size, total: pairItems.get(`${r.ga}|${r.gb}`).size },
          }
        })
      }

      function lineShapes () {
        // One line per item, pair of pieces (or values) and colour, from the
        // centre of its first piece in a segment, or its value's position.
        const seen = new Set()
        const lines = []
        const centre = iv => (iv[0] + iv[1]) / 2
        for (const p of conns) {
          const key = `${p.i}|${p.pa}|${p.pb}|${p.c}`
          if (seen.has(key)) continue
          seen.add(key)
          lines.push({
            p,
            xa: isCat(upper) ? centre(p.a) : p.ea.x.bottom,
            xb: isCat(lower) ? centre(p.b) : p.eb.x.top,
          })
        }
        const beta = mode === 'bundled' ? config.bundling : 0
        if (beta > 0) bundle(lines)
        return lines.map(({ p, xa, xb, xc }) => ({
          id: `${pairKey}|${config.id(state.items[p.i], p.i)}|${p.pa}|${p.pb}|${p.c}`,
          kind: 'line',
          selected: state.selected[p.i],
          color: p.c,
          neutral,
          d: linePath(xa, xb, startY(p.ga, xa), xc ?? (xa + xb) / 2, beta),
          ends: [xa, xb],
          info: { upper, lower, item: p.i },
        }))
      }

      /*
       * Edge bundling: lines that connect the same pair of groups (segments,
       * or ranges of a number axis) pass through a common bundle halfway
       * between the bands, at the mean of their midpoints. Inside the bundle
       * the lines keep their order, side by side, so the bundle's width grows
       * with the number of lines in it.
       */
      function bundle (lines) {
        // Groups of about BUNDLE_GROUP_PX: ranges of a number axis, and
        // segments, with wide segments split into chunks of their own width.
        // (A segment as one group would pull all its lines to one bundle in
        // its middle; chunks of the whole band would split narrow segments
        // that happen to straddle a chunk boundary.)
        const chunkOf = (x, x0, x1, min) => {
          const k = Math.max(min, Math.round((x1 - x0) / BUNDLE_GROUP_PX))
          return x1 > x0 ? Math.max(0, Math.min(k - 1, Math.floor((k * (x - x0)) / (x1 - x0)))) : 0
        }
        const coarse = (row, x, g) => {
          if (g === PLOTS_MISSING) return 'na'
          if (!isCat(row)) return chunkOf(x, row.x0, row.x1, 2)
          const s = row.segmentByKey.get(g) || row
          return `${g}:${chunkOf(x, s.x0, s.x1, 1)}`
        }
        const bundles = [...d3.group(lines, l => `${coarse(upper, l.xa, l.p.ga)}|${coarse(lower, l.xb, l.p.gb)}`).values()]
          .map(ls => ({
            ls,
            want: d3.mean(ls, l => (l.xa + l.xb) / 2),
            width: Math.min(ls.length * 0.25, 16),
          }))
        placeBundles(bundles, Math.min(upper.x0, lower.x0), Math.max(upper.x1, lower.x1))
        for (const { ls, x, width } of bundles) {
          ls.sort((a, b) => a.xa - b.xa || a.xb - b.xb || a.p.c - b.p.c)
          ls.forEach((l, k) => { l.xc = x + (ls.length > 1 ? (k / (ls.length - 1) - 0.5) * width : 0) })
        }
        state.bundleCount += bundles.length
      }

      /*
       * Bundle positions: as far apart as possible, so that each bundle and
       * where its lines go stays visible, and as close as possible to where
       * its lines want it (the mean of their midpoints). In the order of
       * these wishes, neighbours keep a gap of BUNDLE_GAP_SHARE of the free
       * width, shared evenly, plus half their widths. Under that
       * constraint, the positions minimise the squared distance to the
       * wishes, weighted by line count (big bundles move least): isotonic
       * regression after subtracting the cumulative gaps, solved exactly by
       * pool-adjacent-violators, then clamped to the band.
       */
      function placeBundles (bundles, lo, hi) {
        bundles.sort((a, b) => a.want - b.want)
        const n = bundles.length
        if (!n) return
        const free = hi - lo - d3.sum(bundles, b => b.width)
        const gap = Math.max(0, (BUNDLE_GAP_SHARE * free) / (n + 1))
        // offset[k]: how far bundle k must be right of bundle 0 at least.
        const offset = [0]
        for (let k = 1; k < n; k++) offset[k] = offset[k - 1] + (bundles[k - 1].width + bundles[k].width) / 2 + gap
        // Pool adjacent violators on want - offset, weighted by line count.
        const blocks = []
        bundles.forEach((b, k) => {
          blocks.push({ value: b.want - offset[k], weight: b.ls.length, count: 1 })
          while (blocks.length > 1 && blocks[blocks.length - 2].value > blocks[blocks.length - 1].value) {
            const q = blocks.pop()
            const r = blocks[blocks.length - 1]
            r.value = (r.value * r.weight + q.value * q.weight) / (r.weight + q.weight)
            r.weight += q.weight
            r.count += q.count
          }
        })
        let k = 0
        for (const block of blocks) {
          for (let m = 0; m < block.count; m++, k++) bundles[k].x = block.value + offset[k]
        }
        // Keep the bundles inside the band, still at their gaps.
        const left = lo + bundles[0].width / 2
        const right = hi - bundles[n - 1].width / 2
        if (bundles[0].x < left) bundles.forEach((b, k) => { b.x = Math.max(b.x, left + offset[k]) })
        if (bundles[n - 1].x > right) bundles.forEach((b, k) => { b.x = Math.min(b.x, right - (offset[n - 1] - offset[k])) })
      }

      /*
       * A line from (xa, yA) to (xb, yB), with straight extensions from y0 and
       * to endY. Unbundled (beta 0), it is the usual S-curve, split at its
       * midpoint into two cubic segments. Bundled, its middle runs vertically
       * at xc, from ym - h to ym + h, and its controls are interpolated
       * between both shapes. All lines share one shape, so transitions
       * between designs interpolate.
       */
      function linePath (xa, xb, y0, xc, beta) {
        const L = (u, v) => u + (v - u) * beta
        const h = beta * (yB - yA) * 0.14
        const ym1 = ym - h
        const ym2 = ym + h
        const k1 = (ym1 - yA) / 2
        const k2 = (yB - ym2) / 2
        const xm = L((xa + xb) / 2, xc)
        return `M${xa},${y0}L${xa},${yA}` +
          `C${xa},${L((yA + ym) / 2, yA + k1)} ${L((3 * xa + xb) / 4, xc)},${L((yA + 3 * ym) / 4, ym1 - k1)} ${xm},${ym1}` +
          `L${xm},${ym2}` +
          `C${L((xa + 3 * xb) / 4, xc)},${L((3 * ym + yB) / 4, ym2 + k2)} ${xb},${L((ym + yB) / 2, yB - k2)} ${xb},${yB}` +
          `L${xb},${endY}`
      }
    }

    /*
     * Visual crossings between the shapes of one pair of bands: pairs whose
     * order at the upper band differs from their order at the lower band.
     * Counted as inversions with a merge sort, O(m log m).
     */
    function countCrossings (shapes) {
      const pts = shapes.map(s => s.ends).sort((p, q) => p[0] - q[0] || p[1] - q[1])
      let count = 0
      const sort = arr => {
        if (arr.length < 2) return arr
        const mid = arr.length >> 1
        const a = sort(arr.slice(0, mid))
        const b = sort(arr.slice(mid))
        const out = []
        let i = 0
        let j = 0
        while (i < a.length && j < b.length) {
          if (b[j] < a[i]) {
            count += a.length - i
            out.push(b[j++])
          } else {
            out.push(a[i++])
          }
        }
        return out.concat(a.slice(i), b.slice(j))
      }
      // Pairs with the same upper end do not cross: sort them by their
      // lower end above, so they form no inversions.
      sort(pts.map(p => p[1]))
      return count
    }

    // ---------------------------------------------------------------- render --
    function notify () {
      config.onChange(selectedItems(), { filtered: filteredItems(), hasFilters: state.filters.size > 0 })
    }

    function render () {
      const started = performance.now()
      syncOtherDims()
      computeSelection()
      if (!state.width) { // hidden (e.g. collapsed): keep the selection current
        notify()
        return
      }
      updateSegmentOrders()
      const colors = computeColors()
      const { rows, height, x0, x1 } = layout()
      svg.attr('width', state.width).attr('height', height)
      state.pairModes = pairModes(rows, x1 - x0)
      rows.forEach((row, k) => {
        row.modeTop = k > 0 ? state.pairModes[k - 1].mode : null
        row.modeBottom = k < rows.length - 1 ? state.pairModes[k].mode : null
      })
      placeItems(rows, colors)

      renderChips()
      renderStatus()
      renderLegend(colors)
      renderRows(rows, colors)
      renderConnectionMask(rows, height)
      renderConnections(rows, colors)
      state.metrics.ms = performance.now() - started
      notify()
    }

    function renderChips () {
      const dims = config.dimensions.filter(d => !state.dims.get(d.key).empty)
      chipBar.selectAll('button')
        .data(dims, d => d.key)
        .join(enter => enter.append('button')
          .attr('type', 'button')
          .attr('class', 'parallel-plots-chip')
          .text(d => d.label)
          .on('click', (event, d) => {
            state.order = state.order.includes(d.key)
              ? state.order.filter(k => k !== d.key)
              : state.order.concat([d.key])
            if (!state.order.includes(d.key)) state.filters.delete(d.key)
            render()
          }))
        .classed('active', d => state.order.includes(d.key))
        .attr('aria-pressed', d => state.order.includes(d.key))
    }

    function renderStatus () {
      const n = state.items.length
      const k = d3.sum(state.selected)
      status.selectAll('*').remove()
      status.append('span').text(`Showing ${k} of ${countText(n)}`)
      const label = status.append('label').attr('class', 'parallel-plots-order')
      label.append('span').text('Categories:')
      label.append('select')
        .on('change', event => {
          state.segmentOrder = event.target.value
          render()
        })
        .selectAll('option')
        .data([['crossings', 'fewest crossings'], ['size', 'by size']])
        .join('option')
        .attr('value', d => d[0])
        .property('selected', d => d[0] === state.segmentOrder)
        .text(d => d[1])
      if (config.designSelector) {
        const design = status.append('label').attr('class', 'parallel-plots-order')
        design.append('span').text('Connections:')
        design.append('select')
          .on('change', event => {
            state.design = event.target.value
            render()
          })
          .selectAll('option')
          .data(DESIGN_NAMES)
          .join('option')
          .attr('value', d => d[0])
          .property('selected', d => d[0] === state.design)
          .text(d => d[1])
      }
      if (state.filters.size) {
        status.append('button')
          .attr('type', 'button')
          .attr('class', 'parallel-plots-link')
          .text('Clear filters')
          .on('click', clearFilters)
      }
    }

    function renderLegend (colors) {
      const dim = colors.dim
      legend.selectAll('*').remove()
      if (!dim) return
      legend.append('span').attr('class', 'parallel-plots-legend-title')
        .text(`Colour: ${fullLabel(dim)}${dim.multi ? ' (items in several categories are split between their colours)' : ''}`)
      colors.labels.forEach((label, k) => {
        const entry = legend.append('span').attr('class', 'parallel-plots-legend-entry')
        entry.append('span').attr('class', 'parallel-plots-swatch').style('background', colors.palette[k])
        entry.append('span').text(label)
      })
    }

    function renderRows (rows, colors) {
      const t = svg.transition().duration(instant() ? 0 : 450)
      rowLayer.selectAll('g.parallel-plots-row')
        .data(rows, r => r.key)
        .join(
          enter => enter.append('g')
            .attr('class', 'parallel-plots-row')
            .attr('transform', r => `translate(0,${r.top})`)
            .style('opacity', 0)
            .call(g => g.transition(t).style('opacity', 1)),
          // Opacity too: a redraw interrupts a running fade in (or out).
          update => update.call(g => g.transition(t).attr('transform', r => `translate(0,${r.top})`).style('opacity', 1)),
          exit => exit.transition(t).style('opacity', 0).remove()
        )
        .each(function (row) {
          const g = d3.select(this)
          // Row coordinates are relative to row.top from here on.
          const local = { ...row, bandTop: row.bandTop - row.top, bandBottom: row.bandBottom - row.top }
          drawLabel(g, row)
          g.selectAll('.parallel-plots-band').remove()
          const band = g.insert('g', '.parallel-plots-brush').attr('class', 'parallel-plots-band')
          if (row.dim.type === 'categorical') drawSegments(band, local, colors)
          else if (row.dim.type === 'geo') drawGeo(g, band, local, colors)
          else drawHistogram(g, band, local, colors)
        })
    }

    function drawLabel (g, row) {
      const label = g.selectAll('g.parallel-plots-label').data([row]).join(enter => {
        const l = enter.append('g').attr('class', 'parallel-plots-label')
        // Invisible hit area, so the whole label can be grabbed.
        l.append('rect').attr('class', 'parallel-plots-label-hit')
        l.append('text').attr('class', 'parallel-plots-handle')
        l.append('text').attr('class', 'parallel-plots-label-text')
        l.append('text').attr('class', 'parallel-plots-color-toggle').text('○ colour')
          .append('title').text(`Colour the ${config.noun[1]} by this dimension (click again to turn colours off)`)
        l.append('text').attr('class', 'parallel-plots-clear').text('✕ clear')
        l.append('text').attr('class', 'parallel-plots-projection-toggle').text('○ equal area')
          .append('title').text('Equal Earth projection: equal areas, less stretched towards the poles')
        l.call(d3.drag()
          .container(rowLayer.node())
          .filter(event => !event.target.classList.contains('parallel-plots-color-toggle') &&
            !event.target.classList.contains('parallel-plots-clear') &&
            !event.target.classList.contains('parallel-plots-projection-toggle'))
          .on('start', dragStart)
          .on('drag', dragMove)
          .on('end', dragEnd))
        return l
      })
      // Side labels: name on the first line, controls on the second.
      const nameY = row.side ? row.bandTop - row.top + 13 : 16
      const controlsY = row.side ? nameY + 16 : 16
      const lx = G.marginX + row.labelIndent // indented for breakdowns of "Other"
      label.select('.parallel-plots-handle').attr('x', lx).attr('y', nameY).text('⠿')
      const text = label.select('.parallel-plots-label-text').attr('x', lx + 16).attr('y', nameY)
        .text(row.side ? fitText(row.dim.label, G.sideLabelW - 24 - row.labelIndent, '600 13px system-ui, sans-serif') : row.dim.label)
      const textWidth = text.node().getComputedTextLength() || row.dim.label.length * 8
      const colorX = row.side ? lx + 16 : lx + 24 + textWidth
      label.select('.parallel-plots-label-hit')
        .attr('x', 0).attr('y', row.side ? 0 : 0)
        .attr('width', row.side ? G.marginX + G.sideLabelW - 4 : colorX)
        .attr('height', row.side ? Math.max(controlsY + 6, row.bandBottom - row.top) : G.labelH)
      const isColor = state.colorBy === row.key
      label.select('.parallel-plots-color-toggle')
        .style('display', row.dim.type === 'geo' ? 'none' : null) // locations have no colours
        .attr('x', colorX)
        .attr('y', controlsY)
        .classed('active', isColor)
        .on('click', () => {
          state.colorBy = isColor ? null : row.key // a second click turns colours off
          render()
        })
      label.select('.parallel-plots-color-toggle').node().firstChild.nodeValue = isColor ? '● colour' : '○ colour'
      // Maps have no colours; the same place toggles the projection.
      const equalEarth = row.dim.type === 'geo' && (state.projection.get(row.key) || row.dim.projection) === 'equalEarth'
      label.select('.parallel-plots-projection-toggle')
        .style('display', row.dim.type === 'geo' ? null : 'none')
        .attr('x', colorX)
        .attr('y', controlsY)
        .classed('active', equalEarth)
        .on('click', () => {
          state.projection.set(row.key, equalEarth ? 'equirectangular' : 'equalEarth')
          render()
        })
      label.select('.parallel-plots-projection-toggle').node().firstChild.nodeValue = equalEarth ? '● equal area' : '○ equal area'
      // Beside the label, or with side labels on the next line for maps.
      const clearBelow = row.dim.type === 'geo' && row.side
      label.select('.parallel-plots-clear')
        .attr('x', clearBelow ? colorX : row.dim.type === 'geo' ? colorX + 92 : colorX + 64)
        .attr('y', clearBelow ? controlsY + 16 : controlsY)
        .style('display', state.filters.has(row.key) ? null : 'none')
        .on('click', () => {
          state.filters.delete(row.key)
          render()
        })
    }

    function drawSegments (band, row, colors) {
      const dim = row.dim
      const filter = state.filters.get(row.key)
      const n = state.items.length
      // Selected items per segment, split by colour.
      // In the band that defines the colours, every piece has the colour of
      // its own segment; elsewhere an item is split between its colours.
      const byColour = row.key === state.colorBy
      const selectedByColor = new Map()
      for (let i = 0; i < n; i++) {
        if (!state.selected[i]) continue
        const cs = colors.shares[i]
        for (const seg of dim.setsOf[i]) {
          if (!selectedByColor.has(seg)) selectedByColor.set(seg, new Map())
          const m = selectedByColor.get(seg)
          if (byColour) m.set(dim.segmentIndex.get(seg), (m.get(dim.segmentIndex.get(seg)) || 0) + 1)
          else cs.forEach(c => m.set(c, (m.get(c) || 0) + 1 / cs.length))
        }
      }
      // Items of each segment that are in other segments of this row as well.
      const shared = new Map()
      if (dim.multi) {
        for (let i = 0; i < n; i++) {
          if (dim.setsOf[i].length < 2) continue
          for (const seg of dim.setsOf[i]) shared.set(seg, (shared.get(seg) || 0) + 1)
        }
      }
      row.segments.forEach(s => {
        const w = s.x1 - s.x0
        const sg = band.append('g').attr('class', 'parallel-plots-segment')
          .classed('filtered', !!(filter && filter.values.has(s.seg)))
        // Slide from the previous position when the order changed, in step
        // with the connections.
        const posKey = `${row.key}|${s.seg}`
        const dx = (state.segmentX.get(posKey) ?? s.x0) - s.x0
        state.segmentX.set(posKey, s.x0)
        if (Math.abs(dx) > 0.5 && !instant()) {
          sg.attr('transform', `translate(${dx},0)`)
            .transition().duration(450).attr('transform', 'translate(0,0)')
        }
        sg.append('rect').attr('class', 'parallel-plots-segment-bg')
          .attr('x', s.x0).attr('y', row.bandTop).attr('width', Math.max(w, 0.5)).attr('height', G.catH)
        const byColor = selectedByColor.get(s.seg) || new Map()
        drawFills(sg, row, s.x0, w, row.bandTop, byColor, s.count, colors)
        if (filter && filter.values.has(s.seg)) {
          sg.append('rect').attr('class', 'parallel-plots-segment-outline')
            .attr('x', s.x0).attr('y', row.bandTop).attr('width', Math.max(w, 1)).attr('height', G.catH)
        }
        const name = segmentName(dim, s.seg)
        const label = fitText(`${name} ${s.count}`, w - 8) || fitText(name, w - 8)
        if (label) {
          sg.append('text').attr('class', 'parallel-plots-segment-label')
            .attr('x', s.x0 + 4).attr('y', row.bandTop + G.catH / 2 + 4).text(label)
        }
        sg.on('click', () => toggleSegment(row.key, s.seg))
          .on('mouseenter', event => {
            const selectedCount = d3.sum(byColor.values())
            let html = `<strong>${escapeHtml(dim.label)}: ${escapeHtml(name)}</strong><br>${countText(s.count)}, ${selectedCount} selected`
            if (shared.get(s.seg)) html += `<br>${shared.get(s.seg)} of them also in other categories`
            if (s.seg === PLOTS_OTHER) {
              html += '<br><span class="parallel-plots-muted">' +
                dim.otherValues.slice(0, 12).map(([v, c]) => `${escapeHtml(v)} (${c})`).join(', ') +
                (dim.otherValues.length > 12 ? ', …' : '') + '</span>'
            }
            html += '<br><span class="parallel-plots-muted">Click to filter</span>'
            showTooltip(event, html)
          })
          .on('mousemove', moveTooltip)
          .on('mouseleave', hideTooltip)
      })
    }

    /*
     * Fill of a segment (or n/a box) showing its selected items, from the left
     * like the selected connections (see ports): stacked by colour in the band
     * that defines the colours, one neutral block elsewhere.
     */
    function drawFills (parent, row, x0, w, y, byColor, count, colors) {
      const share = c => (w * c) / Math.max(count, 1)
      if (row.key !== state.colorBy) {
        const selected = d3.sum(byColor.values())
        if (selected) {
          parent.append('rect').attr('class', 'parallel-plots-segment-fill parallel-plots-selected-fill')
            .attr('x', x0).attr('y', y).attr('width', share(selected)).attr('height', G.catH)
        }
        return
      }
      let x = x0
      ;[...byColor].sort((a, b) => a[0] - b[0]).forEach(([c, k]) => {
        parent.append('rect').attr('class', 'parallel-plots-segment-fill')
          .attr('x', x).attr('y', y).attr('width', share(k)).attr('height', G.catH)
          .attr('fill', colors.palette[c])
        x += share(k)
      })
    }

    function drawHistogram (g, band, row, colors) {
      const dim = row.dim
      const n = state.items.length
      const w = row.binW
      const total = row.binTotal
      const sel = Array.from({ length: row.bins }, () => new Map())
      let naTotal = 0
      const naSel = new Map()
      for (let i = 0; i < n; i++) {
        const vs = dim.valuesOf[i]
        const cs = colors.shares[i]
        const add = m => cs.forEach(c => m.set(c, (m.get(c) || 0) + 1 / cs.length))
        if (!vs.length) {
          naTotal++
          if (state.selected[i]) add(naSel)
          continue
        }
        if (!state.selected[i]) continue
        for (const v of vs) add(sel[row.binOf(v)])
      }
      const h = row.barH
      const base = row.bandBottom
      band.append('line').attr('class', 'parallel-plots-baseline')
        .attr('x1', row.x0).attr('x2', row.x1).attr('y1', base).attr('y2', base)
      if (dim.display === 'axis') {
        // A plain axis, as in parallel coordinates, with a rug: a tick per
        // value, the context in grey, selected values in their colour.
        const ticks = new Map()
        for (let i = 0; i < n; i++) {
          const k = state.selected[i] ? colors.keys[i] : -1
          if (!ticks.has(k)) ticks.set(k, [])
          for (const v of dim.valuesOf[i]) ticks.get(k).push(row.scale(v))
        }
        ;[...ticks].sort((a, b) => a[0] - b[0]).forEach(([k, xs]) => {
          band.append('path').attr('class', k < 0 ? 'parallel-plots-rug' : 'parallel-plots-rug selected')
            .attr('stroke', k < 0 ? CONTEXT : colors.palette[k])
            .attr('d', xs.map(x => `M${x},${base - G.rugH + 3}V${base}`).join(''))
        })
      }
      total.forEach((c, b) => {
        if (dim.display === 'axis') return
        if (!c) return
        const x = row.x0 + b * w + 0.5
        band.append('rect').attr('class', 'parallel-plots-bar-bg')
          .attr('x', x).attr('width', Math.max(1, w - 1)).attr('y', base - h(c)).attr('height', h(c))
        let y = base
        ;[...sel[b]].sort((p, q) => p[0] - q[0]).forEach(([k, count]) => {
          band.append('rect').attr('fill', colors.palette[k])
            .attr('x', x).attr('width', Math.max(1, w - 1)).attr('y', y - h(count)).attr('height', h(count))
          y -= h(count)
        })
      })
      // Axis
      const axis = d3.axisBottom(row.scale).tickSizeOuter(0)
        .tickValues(row.tickValues).tickFormat(row.tickFormat)
      band.append('g').attr('class', 'parallel-plots-axis')
        .attr('transform', `translate(0,${base})`).call(axis)
      drawNaBox(band, row, colors, naTotal, naSel)
      drawBrush(g, row)
    }

    /*
     * A geographic band: land (when outlines are loaded), a point per
     * location (context grey, selected ones in their colour), and below the
     * map a strip with meridians, which scrolls the map around the earth
     * when dragged (as does scrolling sideways over the map). Dragging on
     * the map draws a box that filters by location.
     */
    const landPaths = new Map() // centre -> path of the land, in radians
    // Land (or with land = {type: 'Sphere'}, the outline of the earth) in
    // projection units at scale 1, around the centre; see row.mapTransform.
    function landPath (center, projection, land = config.land || api.land) {
      if (!land) return null
      const key = `${projection}:${center}:${land.type}`
      if (!landPaths.has(key)) {
        if (landPaths.size > 40) landPaths.clear()
        const p = (projection === 'equalEarth' ? d3.geoEqualEarth() : d3.geoEquirectangular())
          .rotate([-center, 0]).scale(1).translate([0, 0]).precision(0.1)
        landPaths.set(key, d3.geoPath(p).digits(4)(land))
      }
      return landPaths.get(key)
    }

    function drawGeo (g, band, row, colors) {
      const dim = row.dim
      const n = state.items.length
      const top = row.bandTop
      const base = row.bandBottom
      const width = row.x1 - row.x0
      const h = base - top
      const yOf = lat => row.latY(lat) - row.top // row coordinates
      const clipId = `${uid}-map-${row.index}`
      band.append('clipPath').attr('id', clipId)
        .append('rect').attr('x', row.x0).attr('y', top).attr('width', width).attr('height', h)
      const map = band.append('g').attr('class', 'parallel-plots-map').attr('clip-path', `url(#${clipId})`)
      // The projection works in its units around the centre; stretch it to the strip.
      const t = row.mapTransform
      const transform = `translate(${t.tx},${t.ty - row.top}) scale(${t.kx},${t.ky})`
      if (row.projection === 'equirectangular') {
        map.append('rect').attr('class', 'parallel-plots-geo-sea').attr('x', row.x0).attr('y', top).attr('width', width).attr('height', h)
      } else {
        map.append('path').attr('class', 'parallel-plots-geo-sea').attr('d', landPath(row.center, row.projection, { type: 'Sphere' }))
          .attr('transform', transform)
      }
      const d = landPath(row.center, row.projection)
      if (d) map.append('path').attr('class', 'parallel-plots-geo-land').attr('d', d).attr('transform', transform)
      // Meridians run like drops from both edges through the equator, where
      // every projection here has x = longitude.
      map.append('path').attr('class', 'parallel-plots-geo-grid')
        .attr('d', row.meridians.map(m => row.dropPath([m.lon, 0], true, true, row.top)).join('') + `M${row.x0},${yOf(0)}H${row.x1}`)
      // Drop lines are redundant: a point's x is its longitude, where its
      // connections meet the map's edge. So the selected items get full drops
      // only while they are few (GEO_FULL_DROPS locations); otherwise stubs
      // that fade out within GEO_STUB px of the connected edges, so lines do
      // not cover the land. Unselected items get no drops. Hovering a point
      // shows its full drops (see drawGeoBrush).
      const points = []
      for (let i = 0; i < n; i++) {
        const k = state.selected[i] ? colors.keys[i] : -1
        for (const l of dim.valuesOf[i]) {
          const [x, y] = row.pointOf(l)
          points.push({ i, l, x, y: y - row.top, k })
        }
      }
      const fromTop = row.modeTop !== null
      const toBottom = row.modeBottom !== null
      const drop = l => row.dropPath(l, fromTop, toBottom, row.top)
      const chosen = points.filter(p => p.k >= 0)
      if ((fromTop || toBottom) && chosen.length) {
        let layer = map
        if (chosen.length > GEO_FULL_DROPS) {
          const maskId = `${uid}-stubs-${row.index}`
          const defs = band.append('defs')
          const grad = defs.append('linearGradient').attr('id', `${maskId}-fade`).attr('gradientUnits', 'userSpaceOnUse')
            .attr('x1', 0).attr('x2', 0).attr('y1', top).attr('y2', base)
          const f = Math.min(0.5, GEO_STUB / h)
          ;[[0, fromTop], [f, false], [1 - f, false], [1, toBottom]].forEach(([offset, on]) => {
            grad.append('stop').attr('offset', offset).attr('stop-color', '#fff').attr('stop-opacity', on ? 1 : 0)
          })
          defs.append('mask').attr('id', maskId).attr('maskUnits', 'userSpaceOnUse')
            .attr('x', row.x0).attr('y', top).attr('width', width).attr('height', h)
            .append('rect').attr('x', row.x0).attr('y', top).attr('width', width).attr('height', h).attr('fill', `url(#${maskId}-fade)`)
          layer = map.append('g').attr('class', 'parallel-plots-geo-stubs').attr('mask', `url(#${maskId})`)
        }
        // Grey, as the connections they continue (the pies show colours).
        layer.append('path').attr('class', 'parallel-plots-geo-drop selected')
          .attr('d', chosen.map(p => drop(p.l)).join(''))
      }
      // Points close together (in one cell of GEO_CELL px) merge at their
      // mean position into a pie whose area counts all of them: a slice per
      // colour for the selected ones (an item in several categories split
      // 1/k between their colours, in legend order, from 12 o'clock), and a
      // grey slice for the rest, so the pie shows the selection's share of
      // the place. Radii grow with √count, scaled down so that the largest
      // pie stays GEO_MAX_R.
      const cells = new Map()
      for (const p of points) {
        const key = `${Math.floor((p.x - row.x0) / GEO_CELL)},${Math.floor((p.y - top) / GEO_CELL)}`
        let c = cells.get(key)
        if (!c) cells.set(key, (c = { x: 0, y: 0, count: 0, selected: 0, byColour: new Map(), items: [] }))
        c.x += p.x
        c.y += p.y
        c.count++
        if (!c.items.includes(p.i)) c.items.push(p.i)
        if (p.k >= 0) {
          c.selected++
          const cs = colors.shares[p.i]
          for (const k of cs) c.byColour.set(k, (c.byColour.get(k) || 0) + 1 / cs.length)
        }
      }
      const list = [...cells.values()].map(c => ({ ...c, x: c.x / c.count, y: c.y / c.count }))
      const largest = d3.max(list, c => c.count) || 1
      const unit = Math.min(GEO_R, GEO_MAX_R / Math.sqrt(largest))
      const radius = count => Math.max(GEO_MIN_R, unit * Math.sqrt(count))
      list.forEach(c => { c.r = radius(c.count) })
      const pie = d3.pie().sort(null).value(d => d.count)
      const circle = (x, y, r) => `M${x - r},${y}a${r},${r} 0 1,0 ${2 * r},0a${r},${r} 0 1,0 ${-2 * r},0`
      // Places without a selected item: plain grey discs, in one path.
      map.append('path').attr('class', 'parallel-plots-geo-context').attr('fill', CONTEXT)
        .attr('d', list.filter(c => !c.selected).map(c => circle(c.x, c.y, c.r)).join(''))
      const dots = map.append('g').attr('class', 'parallel-plots-geo-dots')
      list.filter(c => c.selected).sort((a, b) => b.count - a.count).forEach(c => {
        const parts = [...c.byColour].sort((a, b) => a[0] - b[0]).map(([k, count]) => ({ k, count }))
        if (c.selected < c.count) parts.push({ k: -1, count: c.count - c.selected })
        const cell = dots.append('g').attr('class', 'parallel-plots-geo-pie').attr('transform', `translate(${c.x},${c.y})`)
        const cls = d => (d.k < 0 ? 'parallel-plots-geo-slice context' : 'parallel-plots-geo-slice')
        const fill = d => (d.k < 0 ? CONTEXT : colors.palette[d.k])
        if (parts.length === 1) {
          cell.append('circle').attr('class', cls(parts[0])).attr('r', c.r).attr('fill', fill(parts[0]))
        } else {
          const arc = d3.arc().innerRadius(0).outerRadius(c.r)
          cell.selectAll('path').data(pie(parts)).join('path')
            .attr('class', d => cls(d.data)).attr('fill', d => fill(d.data)).attr('d', arc)
        }
        cell.append('circle').attr('class', 'parallel-plots-geo-outline').attr('r', c.r)
      })
      map.append('g').attr('class', 'parallel-plots-geo-hover')
      g.node().plotsGeo = { cells: list, drop, map }
      // The strip below: meridians, and a handle to scroll the map.
      band.append('line').attr('class', 'parallel-plots-baseline').attr('x1', row.x0).attr('x2', row.x1).attr('y1', base).attr('y2', base)
      band.selectAll('text.parallel-plots-geo-lon').data(row.meridians).join('text')
        .attr('class', 'parallel-plots-geo-lon').attr('x', m => m.x).attr('y', base + 14).text(m => formatLon(m.lon))
      const pan = g.selectAll('rect.parallel-plots-geo-pan').data([row.key]).join(enter => enter.append('rect')
        .attr('class', 'parallel-plots-geo-pan')
        .call(rect => rect.append('title').text('Drag to scroll the map around the earth'))
        .call(d3.drag()
          .on('start', () => { state.panning = true })
          .on('drag', event => scrollMap(row.key, -event.dx))
          .on('end', () => {
            state.panning = false
            render()
          })))
      pan.attr('x', row.x0).attr('y', base).attr('width', width).attr('height', G.axisH)
      // Scrolling sideways (trackpads, shift + wheel) over the map scrolls it too.
      const node = g.node()
      if (!node.plotsWheel) {
        node.plotsWheel = event => {
          const k = node.__data__ && node.__data__.key
          if (!k || state.dims.get(k)?.type !== 'geo') return
          const dx = event.deltaX || (event.shiftKey ? event.deltaY : 0)
          if (!dx || Math.abs(dx) < Math.abs(event.shiftKey ? 0 : event.deltaY)) return
          event.preventDefault()
          state.panning = true
          scrollMap(k, dx)
          clearTimeout(node.plotsWheelEnd)
          node.plotsWheelEnd = setTimeout(() => {
            state.panning = false
            render()
          }, 200)
        }
        node.addEventListener('wheel', node.plotsWheel, { passive: false })
      }
      // n/a box
      let naTotal = 0
      const naSel = new Map()
      for (let i = 0; i < n; i++) {
        if (dim.valuesOf[i].length) continue
        naTotal++
        if (!state.selected[i]) continue
        const cs = colors.shares[i]
        cs.forEach(c => naSel.set(c, (naSel.get(c) || 0) + 1 / cs.length))
      }
      drawNaBox(band, row, colors, naTotal, naSel)
      drawGeoBrush(g, row)
    }

    // Moves the map by dx pixels: positive moves the view east.
    function scrollMap (key, dx) {
      const width = state.geoWidth.get(key) || 1
      const center = state.geoCenter.has(key) ? state.geoCenter.get(key) : state.dims.get(key).center
      state.geoCenter.set(key, wrapLon(center + (dx / width) * 360))
      render()
    }

    function drawGeoBrush (g, row) {
      const brush = d3.brush()
        .extent([[row.x0, row.bandTop], [row.x1, row.bandBottom]])
        .on('end', event => {
          if (!event.sourceEvent) return // programmatic move
          if (!event.selection) {
            state.filters.delete(row.key)
          } else {
            const [[xa, ya], [xb, yb]] = event.selection
            const ym = (ya + yb) / 2 + row.top // longitudes at the box's middle
            state.filters.set(row.key, {
              kind: 'box',
              lon: [row.lonAtPoint(xa, ym), row.lonAtPoint(xb, ym)],
              lat: [row.latAt(yb + row.top), row.latAt(ya + row.top)],
            })
          }
          render()
        })
      const bg = g.selectAll('g.parallel-plots-brush').data([row.key]).join('g').attr('class', 'parallel-plots-brush')
      bg.call(brush)
      // Hovering a point (the brush covers the map, so through it) shows the
      // full drops of its items, and who they are.
      const hover = event => {
        const geo = g.node().plotsGeo
        if (!geo || event.buttons) return
        const [x, y] = d3.pointer(event, bg.node())
        let best = null
        for (const c of geo.cells) {
          const d = Math.hypot(c.x - x, c.y - y)
          if (d <= c.r + 3 && (!best || d < best.d)) best = { c, d }
        }
        const layer = geo.map.select('.parallel-plots-geo-hover')
        layer.selectAll('*').remove()
        if (!best) return hideTooltip()
        const { c } = best
        const dim = g.datum().dim
        for (const i of c.items) {
          layer.append('path').attr('class', 'parallel-plots-geo-drop hover').attr('d', dim.valuesOf[i].map(geo.drop).join(''))
        }
        const names = c.items.slice().sort((a, b) => state.selected[b] - state.selected[a]).slice(0, 8).map(i => escapeHtml(config.describe(state.items[i], i)))
        showTooltip(event, `<strong>${escapeHtml(dim.label)}</strong>: ${countText(c.items.length)}${c.selected ? `, ${c.items.filter(i => state.selected[i]).length} selected` : ''}<br>` +
          names.join('<br>') + (c.items.length > 8 ? `<br>… and ${c.items.length - 8} more` : ''))
      }
      bg.on('mousemove.hover', hover).on('mouseleave.hover', () => {
        const geo = g.node().plotsGeo
        if (geo) geo.map.select('.parallel-plots-geo-hover').selectAll('*').remove()
        hideTooltip()
      })
      // Show the box where it is in one piece on the current map.
      const f = state.filters.get(row.key)
      const midLat = f && (f.lat[0] + f.lat[1]) / 2
      const xw = f && row.pointOf([f.lon[0], midLat])[0]
      const xe = f && xw + mod(f.lon[1] - f.lon[0], 360) * row.lonScale(midLat)
      if (f && xe <= row.x1 + 0.5) {
        bg.call(brush.move, [[xw, row.latY(f.lat[1]) - row.top], [xe, row.latY(f.lat[0]) - row.top]])
      } else {
        bg.call(brush.move, null)
      }
    }

    function drawNaBox (band, row, colors, naTotal, naSel) {
      const dim = row.dim
      const base = row.bandBottom
      if (dim.hasMissing) {
        const naG = band.append('g').attr('class', 'parallel-plots-na')
        naG.append('rect').attr('class', 'parallel-plots-segment-bg')
          .attr('x', row.naX0).attr('y', base - G.catH).attr('width', G.naW).attr('height', G.catH)
        drawFills(naG, row, row.naX0, G.naW, base - G.catH, naSel, naTotal, colors)
        naG.append('text').attr('class', 'parallel-plots-segment-label')
          .attr('x', row.naX0 + 4).attr('y', base - G.catH / 2 + 4).text(`n/a ${naTotal}`)
        naG.append('text').attr('class', 'parallel-plots-na-caption')
          .attr('x', row.naX0 + G.naW / 2).attr('y', base + 14).text('no value')
        naG.on('mouseenter', event => showTooltip(event,
          `<strong>${escapeHtml(dim.label)}: n/a</strong><br>${countText(naTotal)} without a value`))
          .on('mousemove', moveTooltip)
          .on('mouseleave', hideTooltip)
      }
    }

    function drawBrush (g, row) {
      const brush = d3.brushX()
        .extent([[row.x0, row.bandTop], [row.x1, row.bandBottom]])
        .on('end', event => {
          if (!event.sourceEvent) return // programmatic move
          if (!event.selection) {
            state.filters.delete(row.key)
          } else {
            const [a, b] = event.selection.map(row.scale.invert)
            state.filters.set(row.key, { kind: 'range', range: [+a, +b] })
          }
          render()
        })
      const bg = g.selectAll('g.parallel-plots-brush').data([row.key]).join('g').attr('class', 'parallel-plots-brush')
      bg.call(brush)
      const filter = state.filters.get(row.key)
      if (filter) {
        bg.call(brush.move, filter.range.map(v => row.scale(v)))
      } else {
        bg.call(brush.move, null)
      }
    }

    /*
     * Connections from above run down to a histogram's baseline (the bars
     * cover what falls inside them). Above each bar, from the band's top to
     * the bar's top, the mask fades them out, so they reach towards their bar
     * while its height stays readable. Moves with the rows.
     */
    function renderConnectionMask (rows, height) {
      maskBase.attr('width', state.width).attr('height', height)
      mask.attr('width', state.width).attr('height', height)
      const t = svg.transition().duration(instant() ? 0 : 450)
      mask.selectAll('g.parallel-plots-mask-row')
        .data(rows.filter(r => r.dim.type !== 'categorical' && r.dim.display === 'histogram' && r.side), r => r.key)
        .join(
          enter => enter.append('g').attr('class', 'parallel-plots-mask-row')
            .attr('transform', r => `translate(0,${r.top})`),
          update => update.call(g => g.transition(t).attr('transform', r => `translate(0,${r.top})`))
        )
        .each(function (row) {
          const top = row.bandTop - row.top
          const base = row.bandBottom - row.top
          d3.select(this).selectAll('rect')
            .data(row.binTotal.map((c, b) => ({ b, h: base - row.barH(c) - top })).filter(d => d.h > 0.5))
            .join('rect')
            .attr('fill', `url(#${uid}-fade)`)
            .attr('x', d => row.x0 + d.b * row.binW)
            .attr('width', row.binW)
            .attr('y', top)
            .attr('height', d => d.h)
        })
    }

    function renderConnections (rows, colors) {
      const shapes = []
      state.bundleCount = 0
      const pairs = []
      for (let k = 1; k < rows.length; k++) {
        const { mode, density } = state.pairModes[k - 1]
        const before = state.bundleCount
        const pair = connectionShapes(rows[k - 1], rows[k], colors, mode)
        // Grey lines get lighter as they get denser, so that overlaps show
        // where most lines run (as in parallel coordinates).
        const greyLines = pair.filter(s => s.kind === 'line' && s.neutral && s.selected)
        if (greyLines.length) {
          const perPx = greyLines.length / Math.max(1, rows[k].x1 - rows[k].x0)
          const opacity = Math.max(0.12, Math.min(0.6, 0.2 / Math.sqrt(perPx)))
          for (const s of greyLines) s.opacity = opacity
        }
        pairs.push({
          upper: rows[k - 1].key,
          lower: rows[k].key,
          mode,
          density,
          // What the pair shows: 'ribbons', 'lines' or 'bundles'.
          drawn: pair.every(s => s.kind === 'ribbon') ? 'ribbons' : state.bundleCount > before ? 'bundles' : 'lines',
          marks: pair.length,
          bundles: state.bundleCount - before,
          crossings: countCrossings(pair),
        })
        shapes.push(...pair)
      }
      state.metrics = {
        design: state.design,
        items: state.items.length,
        marks: shapes.length,
        ribbons: shapes.filter(s => s.kind === 'ribbon').length,
        lines: shapes.filter(s => s.kind === 'line').length,
        bundles: state.bundleCount,
        crossings: d3.sum(pairs, p => p.crossings),
        ms: 0,
        pairs,
      }
      // Context (unselected) first, selected on top; within each, wide
      // ribbons first, so narrow ones are drawn on top and stay visible.
      shapes.sort((a, b) => a.selected - b.selected || (b.width || 0) - (a.width || 0))
      const t = connectionLayer.transition().duration(instant() ? 0 : 450)
      connectionLayer.selectAll('path')
        .data(shapes, s => s.id)
        .join(
          enter => enter.append('path').attr('d', s => s.d).style('opacity', 0)
            .call(p => p.transition(t).style('opacity', 1)),
          update => update.call(p => p.transition(t).attr('d', s => s.d).style('opacity', 1)),
          exit => exit.transition(t).style('opacity', 0).remove()
        )
        .attr('class', s => `parallel-plots-${s.kind}${s.selected ? ' selected' : ''}${s.neutral ? ' neutral' : ''}`)
        .each(function (s) {
          const p = d3.select(this)
          // Selected grey connections take their colour from the stylesheet.
          const color = !s.selected ? CONTEXT : s.neutral ? null : colors.palette[s.color]
          if (s.kind === 'ribbon') p.attr('fill', color).attr('stroke', null)
          else p.attr('stroke', color).attr('fill', 'none').style('stroke-opacity', s.opacity ?? null)
        })
        .on('mouseenter', (event, s) => {
          d3.select(event.currentTarget).classed('hover', true).raise()
          showTooltip(event, connectionTooltip(s))
        })
        .on('mousemove', moveTooltip)
        .on('mouseleave', event => {
          d3.select(event.currentTarget).classed('hover', false)
          hideTooltip()
        })
        .on('click', (event, s) => {
          if (s.kind !== 'ribbon') return
          setGroupFilter(s.info.upper, s.info.segA, 'bottom')
          setGroupFilter(s.info.lower, s.info.segB, 'top')
          hideTooltip()
          render()
        })
    }

    function connectionTooltip (s) {
      const { upper, lower } = s.info
      if (s.kind === 'ribbon') {
        return `<strong>${escapeHtml(groupName(upper, s.info.segA, 'bottom'))} → ${escapeHtml(groupName(lower, s.info.segB, 'top'))}</strong><br>` +
          `${escapeHtml(upper.dim.label)} → ${escapeHtml(lower.dim.label)}: ${countText(s.info.total)}` +
          (s.info.count < s.info.total
            ? `, ${s.info.count} ${s.neutral ? (s.selected ? 'selected' : 'not selected') : `in this ${s.selected ? 'colour' : 'unselected part'}`}`
            : '') +
          '<br><span class="parallel-plots-muted">Click to filter on both</span>'
      }
      const i = s.info.item
      return `<strong>${escapeHtml(config.describe(state.items[i], i))}</strong><br>` +
        state.order.map(k => {
          const dim = state.dims.get(k)
          return `${escapeHtml(dim.label)}: ${escapeHtml(formatItemValue(dim, i))}`
        }).join('<br>')
    }

    // A ribbon's end: a segment, or a histogram bin (or n/a).
    // `edge`: the band's edge the ribbon ends at (its groups can differ).
    function binRange (row, g, edge) {
      const w = row.groupW[edge]
      if (row.dim.type === 'geo') return [row.lonAt(row.x0 + g * w), row.lonAt(row.x0 + (g + 1) * w)]
      return [row.scale.invert(row.x0 + g * w), row.scale.invert(row.x0 + (g + 1) * w)].map(Number)
    }

    function groupName (row, g, edge) {
      if (row.dim.type === 'categorical') return segmentName(row.dim, g)
      if (g === PLOTS_MISSING) return `${row.dim.label}: n/a`
      const fmt = v => formatValue(row.dim, v)
      const [lo, hi] = binRange(row, g, edge)
      if (row.dim.type === 'geo') return `${row.dim.label} ${formatLon(lo)} – ${formatLon(hi)}`
      return `${row.dim.label} ${fmt(lo)} – ${fmt(hi)}`
    }

    function setGroupFilter (row, g, edge) {
      if (row.dim.type === 'categorical') state.filters.set(row.key, { kind: 'set', values: new Set([g]) })
      else if (g === PLOTS_MISSING) return
      else if (row.dim.type === 'geo') state.filters.set(row.key, { kind: 'box', lon: binRange(row, g, edge), lat: [-90, 90] })
      else state.filters.set(row.key, { kind: 'range', range: binRange(row, g, edge) })
    }

    // ------------------------------------------------------------ filtering --
    function toggleSegment (key, seg) {
      const f = state.filters.get(key)
      const values = f ? new Set(f.values) : new Set()
      if (values.has(seg)) values.delete(seg)
      else values.add(seg)
      if (values.size) state.filters.set(key, { kind: 'set', values })
      else state.filters.delete(key)
      render()
    }

    function clearFilters () {
      state.filters.clear()
      render()
    }

    function selectedItems () {
      return state.items.filter((_, i) => state.selected[i])
    }

    function filteredItems () {
      return state.items.filter((_, i) => state.own[i])
    }

    // ----------------------------------------------------------- reordering --
    function dragStart (event, row) {
      state.dragging = { key: row.key, offset: event.y - row.top }
      d3.select(this.parentNode).raise().classed('dragging', true)
      connectionLayer.transition('fade').duration(150).style('opacity', 0.15)
      hideTooltip()
    }

    function dragMove (event, row) {
      const y = event.y - state.dragging.offset
      d3.select(this.parentNode).attr('transform', `translate(0,${y})`)
      // Move the dragged dimension to where its centre is now.
      const { rows } = layout()
      const centre = y + row.height / 2
      const others = rows.filter(r => r.key !== row.key)
      let index = others.findIndex(r => centre < r.top + r.height / 2)
      if (index < 0) index = others.length
      const newOrder = others.map(r => r.key)
      newOrder.splice(index, 0, row.key)
      if (newOrder.join() !== state.order.join()) {
        state.order = newOrder
        // Animate the other rows into their new places.
        const positions = new Map(layout().rows.map(r => [r.key, r.top]))
        rowLayer.selectAll('g.parallel-plots-row')
          .filter(r => r.key !== row.key)
          .transition().duration(200)
          .attr('transform', r => `translate(0,${positions.get(r.key)})`)
      }
    }

    function dragEnd () {
      d3.select(this.parentNode).classed('dragging', false)
      state.dragging = null
      connectionLayer.transition('fade').duration(300).style('opacity', 1)
      render()
    }

    // -------------------------------------------------------------- helpers --
    // While dragging a band or scrolling a map, draw without transitions.
    const instant = () => !!(state.dragging || state.panning)

    const measure = document.createElement('canvas').getContext('2d')
    function fitText (text, width, font = '12px system-ui, sans-serif') {
      if (width < 14) return ''
      measure.font = font
      if (measure.measureText(text).width <= width) return text
      for (let k = text.length - 1; k > 1; k--) {
        const t = text.slice(0, k) + '…'
        if (measure.measureText(t).width <= width) return t
      }
      return ''
    }

    function escapeHtml (s) {
      return String(s).replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]))
    }

    function showTooltip (event, html) {
      tooltip.html(html).style('display', 'block')
      moveTooltip(event)
    }

    function moveTooltip (event) {
      const node = tooltip.node()
      const pad = 14
      let x = event.clientX + pad
      let y = event.clientY + pad
      if (x + node.offsetWidth > window.innerWidth - 8) x = event.clientX - node.offsetWidth - pad
      if (y + node.offsetHeight > window.innerHeight - 8) y = event.clientY - node.offsetHeight - pad
      tooltip.style('left', `${x}px`).style('top', `${y}px`)
    }

    function hideTooltip () {
      tooltip.style('display', 'none')
    }

    // --------------------------------------------------------------- sizing --
    const resizeObserver = new ResizeObserver(entries => {
      const width = Math.floor(entries[0].contentRect.width)
      // Width 0: hidden. Rendering waits until the view is visible again.
      if (width !== state.width) {
        state.width = width
        if (width) render()
      }
    })
    resizeObserver.observe(container)
    state.width = Math.floor(container.getBoundingClientRect().width)

    setItems(items)

    return {
      setItems,
      setActive (keys) {
        state.order = keys.filter(k => state.dims.has(k) && !state.dims.get(k).empty)
        render()
      },
      setColorBy (key) {
        state.colorBy = state.dims.has(key) && state.dims.get(key).type !== 'geo' ? key : null
        render()
      },
      setSegmentOrder (order) {
        state.segmentOrder = order === 'size' ? 'size' : 'crossings'
        render()
      },
      // Projection of a map band: 'equirectangular' or 'equalEarth'.
      setProjection (key, projection) {
        if (state.dims.has(key) && state.dims.get(key).type === 'geo' && PROJECTIONS.includes(projection)) {
          state.projection.set(key, projection)
          render()
        }
      },
      setDesign (design) {
        state.design = DESIGNS.includes(design) ? design : 'hybrid'
        render()
      },
      metrics: () => (state.metrics ? { ...state.metrics, pairs: state.metrics.pairs.map(p => ({ ...p })) } : null),
      setContext (predicate) {
        state.context = predicate || null
        render()
      },
      getState,
      setState (saved) {
        applyState(saved)
        render()
      },
      clearFilters,
      selected: selectedItems,
      filtered: filteredItems,
      hasFilters: () => state.filters.size > 0,
      destroy () {
        resizeObserver.disconnect()
        tooltip.remove()
        root.selectAll('*').remove()
      },
    }
  }

  // `land`: outlines for geographic bands, set by parallel-plots-world.js.
  const api = { createParallelPlots, inferDimensions, designs: DESIGNS.slice(), version: VERSION, land: null }
  return api
})
