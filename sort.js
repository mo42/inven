// Sorting of the item cards on the overview page. Sorting only reorders the
// card elements; search and filters (script.js) keep hiding and showing them.

const SORT_STORAGE_KEY = 'inven.sort';

// How to read each sort key from a card's data attributes.
const SORT_KEYS = {
  id: { kind: 'number' },
  description: { kind: 'text' },
  category: { kind: 'text' },
  location: { kind: 'text' },
  container: { kind: 'text' },
  date: { kind: 'date' },
  expiry: { kind: 'date' },
  value: { kind: 'number' },
  price: { kind: 'number' },
  quantity: { kind: 'number' },
};

const textCollator = new Intl.Collator(undefined, { numeric: true, sensitivity: 'base' });

function sortValue(card, key) {
  const raw = card.dataset[key];
  if (raw === undefined || raw === '') return null;
  switch (SORT_KEYS[key].kind) {
    case 'number': {
      const n = Number(raw);
      return Number.isFinite(n) ? n : null;
    }
    case 'date': {
      const t = Date.parse(raw);
      return Number.isFinite(t) ? t : null;
    }
    default:
      return raw;
  }
}

function compareValues(kind, a, b) {
  return kind === 'text' ? textCollator.compare(a, b) : a - b;
}

// Cards in the order given by the attribute; items without a value always
// come last, ties keep their ID order.
function sortByAttribute(cards, key, descending) {
  const kind = SORT_KEYS[key].kind;
  const entries = cards.map(card => ({ card, v: sortValue(card, key), id: Number(card.dataset.id) }));
  entries.sort((x, y) => {
    if (x.v === null || y.v === null) {
      if (x.v === y.v) return x.id - y.id;
      return x.v === null ? 1 : -1;
    }
    const c = compareValues(kind, x.v, y.v);
    return (descending ? -c : c) || x.id - y.id;
  });
  return entries.map(e => e.card);
}

function placeCards(grid, ordered) {
  const fragment = document.createDocumentFragment();
  ordered.forEach(card => fragment.appendChild(card));
  grid.appendChild(fragment);
}

function loadSortState() {
  try {
    const saved = JSON.parse(localStorage.getItem(SORT_STORAGE_KEY));
    if (saved && typeof saved.key === 'string') return saved;
  } catch (_) { /* storage unavailable or corrupt */ }
  return { key: 'id', descending: false };
}

function saveSortState(state) {
  try {
    localStorage.setItem(SORT_STORAGE_KEY, JSON.stringify(state));
  } catch (_) { /* storage unavailable */ }
}

document.addEventListener('DOMContentLoaded', () => {
  const grid = document.querySelector('.grid-container');
  const chips = Array.from(document.querySelectorAll('.sort-chip'));
  if (!grid || chips.length === 0) return;

  const cards = Array.from(grid.querySelectorAll('.grid-item'));
  const state = loadSortState();
  if (!(state.key in SORT_KEYS)) state.key = 'id';

  function apply() {
    chips.forEach(chip => {
      const active = chip.dataset.sort === state.key;
      chip.classList.toggle('active', active);
      chip.setAttribute('aria-pressed', active ? 'true' : 'false');
      chip.classList.toggle('descending', active && state.descending);
      chip.title = active ? 'Click again to reverse the order' : '';
    });
    placeCards(grid, sortByAttribute(cards, state.key, state.descending));
    saveSortState(state);
  }

  chips.forEach(chip => chip.addEventListener('click', () => {
    if (chip.dataset.sort === state.key) {
      state.descending = !state.descending;
    } else {
      state.key = chip.dataset.sort;
      state.descending = false;
    }
    apply();
    chip.scrollIntoView({ block: 'nearest', inline: 'nearest' });
  }));

  apply();
});
