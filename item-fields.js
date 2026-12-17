// Multi-select fields for category, container and location on the add/edit
// item form. Each plain text input becomes a list of chips with a menu of the
// values already in use; several values are stored as "book, toy".
//
// Picking a value suggests the most likely ones for the fields that are still
// empty, from similar items. A suggestion is only saved once it is confirmed.

const ITEM_FIELDS = ['category', 'container', 'location'];

function splitValues(text) {
  const seen = new Set();
  return (text || '').split(',').map(v => v.trim()).filter(v => {
    const key = v.toLowerCase();
    if (!v || seen.has(key)) return false;
    seen.add(key);
    return true;
  });
}

// Values of `field` in `items` with the number of items, most frequent first.
// Spellings that differ only in case count as one; the most common one wins.
function countValues(items, field) {
  const counts = new Map(); // lower case -> { count, spellings }
  items.forEach(item => item[field].forEach(value => {
    const key = value.toLowerCase();
    if (!counts.has(key)) counts.set(key, { count: 0, spellings: new Map() });
    const entry = counts.get(key);
    entry.count++;
    entry.spellings.set(value, (entry.spellings.get(value) || 0) + 1);
  }));
  return [...counts.values()]
    .map(({ count, spellings }) => ({
      value: [...spellings].sort((a, b) => b[1] - a[1])[0][0],
      count,
    }))
    .sort((a, b) => b.count - a.count || a.value.localeCompare(b.value));
}

// The most likely value of `field` given the `chosen` values of the other
// fields: the most common one among the items sharing the most chosen values.
// `rejected` holds lower-case values not to suggest again.
function suggestValue(items, field, chosen, rejected) {
  let best = 0;
  let similar = [];
  items.forEach(item => {
    if (item[field].length === 0) return;
    let score = 0;
    ITEM_FIELDS.forEach(other => {
      if (other === field) return;
      const values = item[other].map(v => v.toLowerCase());
      score += chosen[other].filter(v => values.includes(v.toLowerCase())).length;
    });
    if (score === 0 || score < best) return;
    if (score > best) similar = [];
    best = score;
    similar.push(item);
  });
  const top = countValues(similar, field).find(c => !rejected.has(c.value.toLowerCase()));
  return top ? { ...top, total: similar.length } : null;
}

function newElement(tag, className, text) {
  const el = document.createElement(tag);
  if (className) el.className = className;
  if (text !== undefined) el.textContent = text;
  if (tag === 'button') el.type = 'button';
  return el;
}

document.addEventListener('DOMContentLoaded', () => {
  const form = document.querySelector('form.edit-form');
  if (!form) return;
  const submitBtn = form.querySelector('button[type="submit"]');

  let items = []; // the other items, with lists of values per field
  const fields = ITEM_FIELDS.map(name => createField(name));

  // Reminder next to the submit button, as the fields may be scrolled away.
  const pending = newElement('div', 'pending-suggestions');
  const pendingText = newElement('span');
  const confirmAll = newElement('button', 'link-btn', 'Confirm all');
  pending.setAttribute('role', 'status');
  pending.hidden = true;
  pending.append(pendingText, confirmAll);
  submitBtn.before(pending);
  confirmAll.addEventListener('click', () => {
    fields.forEach(f => f.confirm());
    updatePending();
    submitBtn.focus();
  });

  function updatePending() {
    const n = fields.filter(f => f.suggestion).length;
    pending.hidden = n === 0;
    pendingText.textContent = n === 1
      ? '1 suggestion is not confirmed and will not be saved.'
      : `${n} suggestions are not confirmed and will not be saved.`;
  }

  // Suggest values for the empty fields, from the confirmed values only.
  function updateSuggestions() {
    const chosen = Object.fromEntries(fields.map(f => [f.name, f.values]));
    fields.forEach(f => {
      f.suggest(f.values.length || f.hasText() ? null : suggestValue(items, f.name, chosen, f.rejected));
    });
    updatePending();
  }

  function createField(name) {
    const hidden = form.elements[name]; // submitted with the form
    const id = hidden.id;
    const label = form.querySelector(`label[for="${id}"]`);
    const labelText = label.textContent;
    const box = newElement('div', 'multi-select');
    const input = newElement('input', 'multi-select-input');
    const menu = newElement('ul', 'multi-select-menu');
    const hint = newElement('p', 'suggestion-hint');

    const field = {
      name,
      values: splitValues(hidden.defaultValue),
      suggestion: null,
      rejected: new Set(),
      hasText: () => input.value.trim() !== '',
      suggest,
      confirm,
    };
    let options = [];
    let active = -1;

    const placeholder = hidden.placeholder;
    hidden.type = 'hidden';
    hidden.removeAttribute('id');
    input.type = 'text';
    input.id = id;
    input.autocomplete = 'off';
    input.setAttribute('role', 'combobox');
    input.setAttribute('aria-autocomplete', 'list');
    input.setAttribute('aria-expanded', 'false');
    input.setAttribute('aria-controls', `${id}-menu`);
    input.setAttribute('aria-describedby', `${id}-hint`);
    menu.id = `${id}-menu`;
    menu.setAttribute('role', 'listbox');
    menu.setAttribute('aria-multiselectable', 'true');
    menu.setAttribute('aria-label', labelText);
    menu.hidden = true;
    hint.id = `${id}-hint`;
    hint.setAttribute('role', 'status');
    hint.hidden = true;
    box.append(input, menu);
    hidden.after(box, hint);

    const has = value => field.values.some(v => v.toLowerCase() === value.toLowerCase());

    // Text that was typed but not turned into a chip is submitted too.
    function sync() {
      hidden.value = splitValues([...field.values, input.value].join(',')).join(', ');
    }

    function renderChips() {
      box.querySelectorAll('.chip').forEach(chip => chip.remove());
      field.values.forEach(value => {
        const chip = newElement('span', 'chip');
        const remove = newElement('button', 'chip-btn', '✕');
        remove.setAttribute('aria-label', `Remove ${value} from ${labelText}`);
        remove.addEventListener('click', () => {
          setValues(field.values.filter(v => v !== value));
          input.focus();
        });
        chip.append(newElement('span', 'chip-text', value), remove);
        input.before(chip);
      });
      if (field.suggestion) {
        const { value } = field.suggestion;
        const chip = newElement('span', 'chip suggested');
        const accept = newElement('button', 'chip-btn chip-confirm', '✓ Confirm');
        const reject = newElement('button', 'chip-btn', '✕');
        accept.setAttribute('aria-label', `Confirm ${value} as ${labelText}`);
        reject.setAttribute('aria-label', `Dismiss suggestion ${value} for ${labelText}`);
        accept.addEventListener('click', () => {
          confirm();
          updateSuggestions();
          input.focus();
          closeMenu();
        });
        reject.addEventListener('click', () => {
          field.rejected.add(value.toLowerCase());
          updateSuggestions();
          input.focus();
          closeMenu();
        });
        chip.append(newElement('span', 'chip-text', `${value}?`), accept, reject);
        input.before(chip);
      }
      input.placeholder = field.values.length || field.suggestion ? '' : placeholder;
      box.classList.toggle('has-suggestion', field.suggestion !== null);
    }

    function setValues(values) {
      field.values = values;
      field.suggestion = null;
      sync();
      updateSuggestions();
      renderChips();
    }

    function suggest(suggestion) {
      const before = field.suggestion && field.suggestion.value;
      field.suggestion = suggestion;
      hint.hidden = !suggestion;
      hint.textContent = suggestion
        ? `Suggested: ${suggestion.count} of ${suggestion.total} similar ${suggestion.total === 1 ? 'item' : 'items'}. Not saved until you confirm it.`
        : '';
      // Redraw only on changes: replacing a button that is being pressed
      // would lose the click.
      if (before !== (suggestion && suggestion.value)) renderChips();
    }

    function confirm() {
      if (!field.suggestion) return;
      field.values = [field.suggestion.value];
      sync();
      suggest(null);
    }

    // Turn the typed text into chips, in the spelling already in use.
    function commitText() {
      const known = countValues(items, name);
      const typed = splitValues(input.value)
        .map(v => (known.find(k => k.value.toLowerCase() === v.toLowerCase()) || { value: v }).value)
        .filter(v => !has(v));
      input.value = '';
      setValues([...field.values, ...typed]);
    }

    function toggle(value) {
      input.value = '';
      setValues(has(value)
        ? field.values.filter(v => v.toLowerCase() !== value.toLowerCase())
        : [...field.values, value]);
    }

    function closeMenu() {
      menu.hidden = true;
      active = -1;
      input.setAttribute('aria-expanded', 'false');
      input.removeAttribute('aria-activedescendant');
    }

    function openMenu() {
      const text = input.value.trim();
      const query = text.toLowerCase();
      const known = countValues(items, name);
      field.values.forEach(v => { // new values of this item can be unticked, too
        if (!known.some(k => k.value.toLowerCase() === v.toLowerCase())) known.push({ value: v, count: 0 });
      });
      options = known.filter(k => k.value.toLowerCase().includes(query));
      if (text && !text.includes(',') && !known.some(k => k.value.toLowerCase() === query)) {
        options.push({ value: text, isNew: true });
      }
      active = -1;
      menu.replaceChildren(...options.map((option, i) => {
        const li = newElement('li', 'multi-select-option');
        li.id = `${id}-option-${i}`;
        li.setAttribute('role', 'option');
        li.setAttribute('aria-selected', String(has(option.value)));
        li.append(newElement('span', 'option-text', option.isNew ? `Add “${option.value}”` : option.value));
        if (option.count) li.append(newElement('span', 'option-count', String(option.count)));
        li.addEventListener('click', () => {
          toggle(option.value);
          input.focus();
          closeMenu(); // it would hide the suggestions in the fields below
        });
        return li;
      }));
      menu.hidden = options.length === 0;
      input.setAttribute('aria-expanded', String(!menu.hidden));
      input.removeAttribute('aria-activedescendant');
    }

    function setActive(i) {
      if (menu.hidden) openMenu();
      if (options.length === 0) return;
      active = (i + options.length) % options.length;
      [...menu.children].forEach((li, j) => li.classList.toggle('active', j === active));
      menu.children[active].scrollIntoView({ block: 'nearest' });
      input.setAttribute('aria-activedescendant', menu.children[active].id);
    }

    // Keep the focus in the input while the menu is clicked or scrolled.
    menu.addEventListener('mousedown', e => e.preventDefault());
    box.addEventListener('click', e => {
      if (e.target === box) input.focus();
      if (e.target === box || e.target === input) openMenu();
    });
    input.addEventListener('focus', openMenu);
    input.addEventListener('input', () => {
      if (input.value.includes(',')) commitText();
      sync();
      updateSuggestions(); // typing replaces this field's own suggestion
      openMenu();
    });
    input.addEventListener('keydown', e => {
      if (e.isComposing) return;
      if (e.key === 'ArrowDown') {
        e.preventDefault();
        setActive(active + 1);
      } else if (e.key === 'ArrowUp') {
        e.preventDefault();
        setActive(active < 0 ? -1 : active - 1);
      } else if (e.key === 'Enter' && !menu.hidden && active >= 0) {
        e.preventDefault();
        toggle(options[active].value);
        closeMenu();
      } else if (e.key === 'Enter' && field.hasText()) {
        e.preventDefault();
        commitText();
        closeMenu();
      } else if (e.key === 'Escape') {
        closeMenu();
      } else if (e.key === 'Backspace' && input.value === '' && field.values.length) {
        setValues(field.values.slice(0, -1));
        openMenu();
      }
    });
    input.addEventListener('blur', e => {
      closeMenu();
      // Not on the way to the submit button: new suggestions would move it
      // away under the pointer. The typed text is submitted as it is.
      if (field.hasText() && e.relatedTarget !== submitBtn) commitText();
    });

    sync();
    renderChips();
    return field;
  }

  // Without the list (e.g. offline), the fields still take typed values.
  const itemId = Number((new URL(form.action).pathname.match(/^\/edit\/(\d+)$/) || [])[1] ?? NaN);
  fetch('/inventory')
    .then(response => (response.ok ? response.json() : []))
    .then(inventory => {
      items = inventory.filter(item => item.itemId !== itemId).map(item =>
        Object.fromEntries(ITEM_FIELDS.map(name => [name, splitValues(item[name])])));
      // A field may have been used before the list arrived.
      if (document.activeElement && document.activeElement.matches('.multi-select-input')) {
        document.activeElement.dispatchEvent(new Event('input'));
      }
    })
    .catch(() => {});
});
