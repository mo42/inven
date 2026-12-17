// Multi-select fields for category, container and location on the add/edit
// item form. Each plain text input becomes a list of chips with a menu of the
// values already in use; several values are stored as "book, toy".
//
// Picking a value suggests the most likely ones for the fields that are still
// empty, from similar items. A suggestion is only saved once it is confirmed.
//
// Clicking the text of a chip renames the value in all items of the inventory.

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

  let inventory = null; // all items, with lists of values per field; null until loaded
  let items = []; // the same without the edited item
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
    const renamePanel = newElement('div', 'rename-panel');
    const renameNotice = newElement('p', 'rename-notice');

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
    renamePanel.hidden = true;
    renameNotice.setAttribute('role', 'status');
    renameNotice.hidden = true;
    hidden.after(box, renamePanel, renameNotice, hint);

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
        const rename = newElement('button', 'chip-btn chip-text', value);
        rename.title = 'Rename in all items';
        rename.setAttribute('aria-label', `Rename ${value} in all items`);
        rename.addEventListener('click', () => openRename(value));
        chip.append(rename, remove);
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

    const itemCount = n => `${n} ${n === 1 ? 'item' : 'items'}`;

    function closeRename() {
      renamePanel.hidden = true;
      renamePanel.replaceChildren();
    }

    // Ask for the new name of `value` and rename it in all items at once,
    // independently of saving this form.
    function openRename(value) {
      closeMenu();
      renameNotice.hidden = true;
      const key = value.toLowerCase();
      const known = inventory ? countValues(inventory, name) : [];
      const count = v => (known.find(k => k.value.toLowerCase() === v.toLowerCase()) || { count: 0 }).count;
      const used = count(value);

      const title = newElement('label', '', `Rename “${value}” to`);
      const text = newElement('input', 'text-input');
      const names = newElement('datalist');
      const message = newElement('p', 'rename-message');
      const apply = newElement('button', 'rename-apply', inventory ? `Rename in ${itemCount(used)}` : 'Rename in all items');
      const cancel = newElement('button', 'link-btn', 'Cancel');
      const actions = newElement('div', 'rename-actions');
      text.type = 'text';
      text.id = `${id}-rename`;
      text.value = value;
      text.autocomplete = 'off';
      title.htmlFor = text.id;
      names.id = `${id}-rename-names`;
      text.setAttribute('list', names.id);
      names.append(...known.filter(k => k.value.toLowerCase() !== key).map(k => {
        const option = newElement('option');
        option.value = k.value;
        return option;
      }));
      message.setAttribute('role', 'status');
      actions.append(apply, cancel);

      function describe() {
        const to = text.value.trim();
        const existing = to.toLowerCase() === key ? 0 : count(to);
        apply.disabled = !to || to === value || to.includes(',');
        message.textContent = to.includes(',')
          ? 'A name cannot contain a comma.'
          : existing
            ? `“${to}” already exists (${itemCount(existing)}). The two will be merged, which cannot be undone.`
            : 'Changes all items right away, not only this one.';
        message.classList.toggle('warning', existing > 0 || to.includes(','));
      }

      async function submit() {
        if (apply.disabled) return;
        const to = text.value.trim();
        apply.disabled = true;
        try {
          const response = await fetch('/rename', {
            method: 'POST',
            body: new URLSearchParams({ field: name, from: value, to }),
          });
          if (!response.ok) throw new Error(`the server answered ${response.status}`);
          const { renamed } = await response.json();
          const replace = values => splitValues(
            values.map(v => ([key, to.toLowerCase()].includes(v.toLowerCase()) ? to : v)).join(','));
          (inventory || []).forEach(item => {
            if (item[name].some(v => v.toLowerCase() === key)) item[name] = replace(item[name]);
          });
          closeRename();
          setValues(replace(field.values));
          renameNotice.textContent = `Renamed “${value}” to “${to}” in ${itemCount(renamed)}.`;
          renameNotice.hidden = false;
          input.focus();
          closeMenu();
        } catch (err) {
          message.textContent = `Renaming failed: ${err.message}`;
          message.classList.add('warning');
          apply.disabled = false;
        }
      }

      text.addEventListener('input', describe);
      text.addEventListener('keydown', e => {
        if (e.isComposing) return;
        if (e.key === 'Enter') {
          e.preventDefault(); // don't save the form
          submit();
        } else if (e.key === 'Escape') {
          cancel.click();
        }
      });
      apply.addEventListener('click', submit);
      cancel.addEventListener('click', () => {
        closeRename();
        input.focus();
        closeMenu();
      });
      renamePanel.replaceChildren(title, text, names, message, actions);
      renamePanel.hidden = false;
      describe();
      text.focus();
      text.select();
    }

    function setValues(values) {
      closeRename(); // it may be about a value that is gone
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
    // Likewise for the buttons on the chips: losing the focus would turn typed
    // text into a chip and redraw the button being pressed.
    box.addEventListener('mousedown', e => {
      if (e.target !== input) e.preventDefault();
    });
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
    .then(response => (response.ok ? response.json() : null))
    .then(list => {
      if (!list) return;
      inventory = list.map(item => ({
        itemId: item.itemId,
        ...Object.fromEntries(ITEM_FIELDS.map(name => [name, splitValues(item[name])])),
      }));
      items = inventory.filter(item => item.itemId !== itemId);
      // A field may have been used before the list arrived.
      if (document.activeElement && document.activeElement.matches('.multi-select-input')) {
        document.activeElement.dispatchEvent(new Event('input'));
      }
    })
    .catch(() => {});
});
