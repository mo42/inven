// Smallest edit distance between `pattern` and any substring of `text`
// (approximate substring matching, one O(|pattern| * |text|) pass).
function fuzzySubstringDistance(pattern, text) {
  let prev = Array.from({ length: pattern.length + 1 }, (_, i) => i);
  let best = prev[pattern.length];

  for (let j = 1; j <= text.length; j++) {
    const curr = [0]; // a match may start anywhere in text
    for (let i = 1; i <= pattern.length; i++) {
      const cost = pattern[i - 1] === text[j - 1] ? 0 : 1;
      curr[i] = Math.min(prev[i] + 1, curr[i - 1] + 1, prev[i - 1] + cost);
    }
    best = Math.min(best, curr[pattern.length]);
    prev = curr;
  }
  return best;
}

// ---------------------------------------------------------------------------
// Filtering: the search field and the overview (parallel-plots.js). An item card is
// shown when it passes both. The overview shows what the search hides as
// grey context.
// ---------------------------------------------------------------------------

const OVERVIEW_DIMENSIONS = [
  { key: 'category', label: 'Category', type: 'categorical', separator: ',' },
  { key: 'location', label: 'Location', type: 'categorical', separator: ',' },
  { key: 'container', label: 'Container', type: 'categorical', separator: ',' },
  { key: 'value', label: 'Value', type: 'number', scale: 'symlog' },
  { key: 'price', label: 'Price', type: 'number', scale: 'symlog' },
  { key: 'date', label: 'Purchased', type: 'date' },
  { key: 'expiry', label: 'Expires', type: 'date' },
  { key: 'quantity', label: 'Quantity', type: 'number' },
];

let records = [];           // one per card: { id, text, el, item }
let searchMatches = null;   // ids matching the search, or null without search
let overviewFiltered = null;  // ids passing the overview's filters, or null without filters
let overview = null;

function overviewItem(el) {
  const d = el.dataset;
  const num = v => (v === undefined || v === '' ? null : Number(v));
  return {
    id: Number(d.id),
    description: d.description,
    category: d.category || null,
    location: d.location || null,
    container: d.container || null,
    value: num(d.value),
    price: num(d.price),
    date: d.date || null,
    expiry: d.expiry || null,
    quantity: num(d.quantity),
  };
}

function initRecords() {
  records = Array.from(document.querySelectorAll('.grid-container .grid-item')).map(el => ({
    id: Number(el.dataset.id),
    text: el.textContent.toLowerCase(),
    el,
    item: overviewItem(el),
  }));
}

// Show exactly the cards that pass all filters.
function update() {
  let shown = 0;
  records.forEach(r => {
    const visible = (!searchMatches || searchMatches.has(r.id)) &&
      (!overviewFiltered || overviewFiltered.has(r.id));
    r.el.style.display = visible ? '' : 'none';
    if (visible) shown++;
  });
  const filtered = searchMatches !== null || overviewFiltered !== null;
  document.getElementById('filter-count').textContent = filtered
    ? `Showing ${shown} of ${records.length} items`
    : `${records.length} item${records.length === 1 ? '' : 's'}`;
  document.getElementById('filter-clear').hidden = !filtered;
  document.getElementById('overview-badge').hidden = overviewFiltered === null;
  saveViewState();
}

function computeSearch() {
  const searchValue = document.getElementById('search').value.toLowerCase().trim();
  searchMatches = searchValue
    ? new Set(records
      .filter(r => r.text.includes(searchValue) || fuzzySubstringDistance(searchValue, r.text) <= 1)
      .map(r => r.id))
    : null;
  if (overview) overview.setContext(searchMatches ? item => searchMatches.has(item.id) : null);
}

function handleSearch() {
  computeSearch();
  update();
}

function onOverviewChange(selected, { filtered, hasFilters }) {
  const ids = hasFilters ? new Set(filtered.map(item => item.id)) : null;
  const same = ids === null
    ? overviewFiltered === null
    : overviewFiltered !== null && ids.size === overviewFiltered.size && [...ids].every(id => overviewFiltered.has(id));
  if (same) {
    saveViewState(); // bands, colours or the category order may have changed
    return;
  }
  overviewFiltered = ids;
  update();
}

function clearFilters() {
  document.getElementById('search').value = '';
  computeSearch();
  if (overview) overview.clearFilters(); // calls onOverviewChange
  update();
}

// The overview is created right away, also while collapsed: it then only
// filters (so restored filters apply at once) and draws when opened.
function initOverview(saved) {
  const panel = document.getElementById('overview-panel');
  if (typeof createParallelPlots !== 'function' || records.length === 0) {
    panel.hidden = true;
    return;
  }
  panel.open = saved.open === true;
  overview = createParallelPlots(document.getElementById('overview'), records.map(r => r.item), {
    dimensions: OVERVIEW_DIMENSIONS,
    active: ['category', 'location', 'container', 'value'],
    id: item => item.id,
    describe: item => item.description,
    state: saved.overview || null,
    onChange: onOverviewChange,
  });
  panel.addEventListener('toggle', () => saveViewState());
}

// ---------------------------------------------------------------------------
// Keeping the view: the search, the overview (open or not, bands, filters)
// and the place in the list are kept per browser tab (sessionStorage), so
// they survive editing or adding an item and reloading the page.
// ---------------------------------------------------------------------------

const VIEW_STORAGE_KEY = 'inven-view';
let restoring = true; // don't save while the saved state is being applied

function loadViewState() {
  try {
    const saved = JSON.parse(sessionStorage.getItem(VIEW_STORAGE_KEY));
    if (saved && typeof saved === 'object') return saved;
  } catch (_) { /* storage unavailable or corrupt */ }
  return {};
}

// `focusId`: the card being edited, to scroll back to.
function saveViewState(focusId = null) {
  if (restoring) return;
  const state = {
    search: document.getElementById('search').value,
    open: document.getElementById('overview-panel').open,
    overview: overview ? overview.getState() : null,
    scrollY: window.scrollY,
    focusId,
  };
  try {
    sessionStorage.setItem(VIEW_STORAGE_KEY, JSON.stringify(state));
  } catch (_) { /* storage unavailable */ }
}

// Back on the list: show the card that was edited (if it is still shown),
// or else the place where the list was left.
function restoreScroll(saved, highlight) {
  const card = Number.isInteger(saved.focusId) &&
    records.find(r => r.id === saved.focusId && r.el.style.display !== 'none');
  if (card) {
    card.el.scrollIntoView({ block: 'center' });
    if (highlight) {
      card.el.classList.add('just-edited');
      setTimeout(() => card.el.classList.remove('just-edited'), 2000);
    }
  } else if (saved.scrollY) {
    window.scrollTo(0, saved.scrollY);
  }
}

// ---------------------------------------------------------------------------
// Delete
// ---------------------------------------------------------------------------

function deleteItem(itemId) {
  if (confirm('Are you sure you want to delete the item with ID ' + itemId + '?')) {
    fetch('/inventory/' + itemId, {
      method: 'DELETE',
      headers: {
        'Content-Type': 'application/json',
      },
    }).then(response => {
      if (response.ok) {
        document.getElementById('delete-' + itemId).closest('.grid-item')
          .remove();
        records = records.filter(r => r.id !== itemId);
        if (overview) overview.setItems(records.map(r => r.item));
        update();
      } else {
        alert('Failed to delete item');
      }
    });
  }
}

// A missing photo file: drop the broken image so the placeholder behind it
// shows. Error events don't bubble, so listen while they travel down
// (registered now, before the cards are parsed).
document.addEventListener('error', e => {
  if (e.target instanceof HTMLImageElement && e.target.matches('.item-image')) e.target.remove();
}, true);

document.addEventListener('DOMContentLoaded', () => {
  if (!document.getElementById('overview-panel')) return; // add/edit pages
  const saved = loadViewState();
  initRecords();
  document.getElementById('search').value = typeof saved.search === 'string' ? saved.search : '';
  initOverview(saved);
  computeSearch();
  document.getElementById('search').addEventListener('input', handleSearch);
  document.getElementById('filter-clear').addEventListener('click', clearFilters);
  restoring = false;
  update();

  // Leaving to edit an item (or its photo): remember which one.
  let focusId = null;
  document.querySelector('.grid-container').addEventListener('click', e => {
    const deleteBtn = e.target.closest('.delete-btn');
    if (deleteBtn) {
      deleteItem(Number(deleteBtn.closest('.grid-item').dataset.id));
      return;
    }
    const link = e.target.closest('.edit-btn, .card-media');
    if (link) {
      focusId = Number(link.closest('.grid-item').dataset.id);
      saveViewState(focusId);
    }
  });
  window.addEventListener('pagehide', () => saveViewState(focusId));
  window.addEventListener('pageshow', e => { if (e.persisted) focusId = null; }); // back from the edit page

  // Scroll once sort.js has ordered the cards (its DOMContentLoaded handler
  // runs after this one), and again when photos have loaded and moved the
  // cards, unless the user has scrolled meanwhile.
  let userScrolled = false;
  ['wheel', 'touchmove', 'keydown'].forEach(type =>
    window.addEventListener(type, () => { userScrolled = true; }, { once: true, passive: true }));
  requestAnimationFrame(() => restoreScroll(saved, true));
  window.addEventListener('load', () => { if (!userScrolled) restoreScroll(saved, false); });
});
