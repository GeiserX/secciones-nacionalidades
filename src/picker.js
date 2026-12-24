// A searchable checkbox list for picking several items (municipalities, provinces).

export class Picker {
  /**
   * @param {HTMLElement} root
   * @param {{max?: number, placeholder?: string, onChange: (codes: string[]) => void}} options
   */
  constructor(root, { max = Infinity, placeholder = 'Buscar…', onChange }) {
    this.max = max;
    this.onChange = onChange;
    this.items = [];
    this.selected = [];
    root.innerHTML = '';
    this.search = Object.assign(document.createElement('input'), { type: 'search', placeholder });
    this.search.setAttribute('aria-label', placeholder);
    this.chips = document.createElement('div');
    this.chips.className = 'chips';
    this.list = document.createElement('ul');
    this.note = document.createElement('p');
    this.note.className = 'hint';
    this.note.setAttribute('role', 'status');
    root.append(this.chips, this.search, this.note, this.list);
    this.search.addEventListener('input', () => this.renderList());
    this.list.addEventListener('change', (e) => {
      const code = e.target.value;
      if (e.target.checked) {
        this.selected.push(code);
      } else this.selected = this.selected.filter((c) => c !== code);
      // The list is not rebuilt here: it would drop the focus and the scroll position.
      this.renderChips();
      this.onChange(this.selected.slice());
    });
    this.chips.addEventListener('click', (e) => {
      const button = e.target.closest('button');
      if (!button) return;
      this.selected = 'clear' in button.dataset ? [] : this.selected.filter((c) => c !== button.dataset.code);
      this.render();
      this.onChange(this.selected.slice());
    });
  }

  /** items: [{code, name}] */
  setItems(items, selected = []) {
    this.items = items;
    const known = new Set(items.map((i) => i.code));
    this.selected = selected.filter((c) => known.has(c)).slice(0, this.max);
    this.search.value = '';
    this.render();
  }

  setSelected(codes) {
    this.selected = codes.slice(0, this.max);
    this.render();
  }

  render() {
    this.renderChips();
    this.renderList();
  }

  renderChips() {
    const names = new Map(this.items.map((i) => [i.code, i.name]));
    this.chips.innerHTML = '';
    for (const code of this.selected) {
      const b = document.createElement('button');
      b.type = 'button';
      b.dataset.code = code;
      b.textContent = `${names.get(code) ?? code} ×`;
      b.setAttribute('aria-label', `Quitar ${names.get(code) ?? code}`);
      this.chips.append(b);
    }
    if (this.selected.length > 1) {
      const clear = Object.assign(document.createElement('button'), { type: 'button', className: 'clear', textContent: 'Quitar todos' });
      clear.dataset.clear = '';
      this.chips.append(clear);
    }
    this.syncList();
  }

  /** Blocks the unchecked boxes at the maximum, and says why. */
  syncList() {
    const full = this.selected.length >= this.max;
    for (const box of this.list.querySelectorAll('input')) box.disabled = full && !box.checked;
    const empty = !this.list.childElementCount;
    this.note.textContent = full ? `Has llegado al máximo de ${this.max}. Quita uno para añadir otro.` : empty && this.search.value ? 'Sin resultados.' : '';
    this.list.hidden = empty;
  }

  renderList() {
    const q = normalize(this.search.value);
    const chosen = new Set(this.selected);
    const frag = document.createDocumentFragment();
    for (const item of this.items) {
      if (q && !normalize(item.name).includes(q)) continue;
      const li = document.createElement('li');
      const label = document.createElement('label');
      const box = Object.assign(document.createElement('input'), { type: 'checkbox', value: item.code, checked: chosen.has(item.code) });
      label.append(box, ' ', item.name);
      li.append(label);
      frag.append(li);
    }
    this.list.textContent = '';
    this.list.append(frag);
    this.syncList();
  }
}

export const normalize = (s) => s.normalize('NFD').replace(/\p{Diacritic}/gu, '').toLowerCase();
