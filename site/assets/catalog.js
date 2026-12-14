/* Row-anchor reveal helper for cross-page links into reactable tables. */
(() => {
  const revealTarget = () => {
    let id;
    try { id = decodeURIComponent(location.hash.slice(1)); } catch { return; }
    const section = document.getElementById(id);
    if (section && !section.closest('.reactable')) return;
    const tableId = id.startsWith('plasmid-') ? 'plasmids-table' :
      id.startsWith('transgenic-row-') ? 'transgenics-table' : null;
    if (!tableId) return;
    let reset = false, attempts = 0;
    const reveal = () => {
      if (++attempts > 80) return;
      let ready = false;
      try { ready = window.Reactable && Reactable.getState(tableId); } catch {}
      if (!ready) { setTimeout(reveal, 50); return; }
      if (!reset) {
        reset = true;
        Reactable.setSearch(tableId, undefined);
        Reactable.setAllFilters(tableId, []);
        const tableEl = document.getElementById(tableId);
        if (tableEl) {
          tableEl.querySelectorAll('select.catalogue-select-filter').forEach((sel) => {
            sel.value = '';
          });
        }
        requestAnimationFrame(reveal);
        return;
      }
      const target = document.getElementById(id);
      if (!target) { setTimeout(reveal, 50); return; }
      target.scrollIntoView({ block: 'center' });
      target.focus({ preventScroll: true });
    };
    reveal();
  };

  window.addEventListener('load', revealTarget);
  window.addEventListener('hashchange', revealTarget);
})();
