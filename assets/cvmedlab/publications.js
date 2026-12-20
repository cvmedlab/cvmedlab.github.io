(() => {
  const recent = document.getElementById('recent-papers');
  const list = document.getElementById('paper-list');
  if (!list && !recent) return;
  const base = 'https://raw.githubusercontent.com/cvmedlab/cvmedlab.github.io/publication-data/publications.json';
  const pubmed = p => 'https://pubmed.ncbi.nlm.nih.gov/' + p.id + '/';
  const clean = s => s.toLowerCase().normalize('NFD').replace(/[\u0300-\u036f]/g, '');
  function node(tag, text, href) {
    const el = document.createElement(tag);
    el.textContent = text;
    if (href) el.href = href;
    return el;
  }
  function entry(p, compact) {
    const article = node('article', '');
    const title = node(compact ? 'h3' : 'h2', '');
    title.append(node('a', p.title + (compact ? ' ↗' : ''), pubmed(p)));
    if (compact) {
      article.append(node('small', p.journal + ' · ' + p.year), title);
    } else {
      const info = node('div', '');
      const byline = p.authors.length > 8 ? p.authors.slice(0, 6).join(', ') + ', et al.' : p.authors.join(', ');
      info.append(title, node('p', byline + ' · ' + p.journal), node('a', 'PubMed ↗', pubmed(p)));
      if (/^10\.\d+\//.test(p.doi)) info.append(node('a', 'DOI ↗', 'https://doi.org/' + p.doi));
      article.append(node('time', p.year), info);
    }
    return article;
  }
  let current;
  function show(data) {
    if (!data || !Array.isArray(data.papers) || !data.papers.length ||
        !data.papers.every(p => /^\d+$/.test(p.id) && p.title && p.journal && p.year && Array.isArray(p.authors)) ||
        (current && data.updated <= current.updated)) return;
    current = data;
    const papers = data.papers;
    if (recent) recent.replaceChildren(...papers.slice(0, 2).map(p => entry(p, true)));
    if (!list) return;
    const get = key => document.getElementById('paper-' + key);
    const search = get('search'), year = get('year'), more = get('more');
    const selected = year.value;
    year.replaceChildren(new Option('All years', ''));
    for (const y of new Set(papers.map(p => p.year))) year.add(new Option(y, y));
    year.value = selected;
    get('date').textContent = 'List updated ' + data.updated;
    document.querySelector('.pub-tools').hidden = false;
    let limit = 15;
    function render(extend = false) {
      const terms = clean(search.value.trim()).split(/\s+/);
      const hits = papers.filter(p => {
        if (year.value && String(p.year) !== year.value) return false;
        const index = clean([p.title, ...p.authors, p.journal, p.id, p.doi].join(' '));
        return terms.every(t => index.includes(t));
      });
      const start = extend ? limit : 0;
      limit = start + 15;
      if (!extend) list.replaceChildren();
      for (const p of hits.slice(start, limit)) list.append(entry(p, false));
      if (!hits.length) list.append(node('p', 'No matching papers. Try a different term or clear the filters.'));
      get('count').textContent = 'Showing ' + Math.min(limit, hits.length) + ' of ' + hits.length + ' publications';
      more.hidden = hits.length <= limit;
      if (extend) list.children[start]?.querySelector('a')?.focus();
    }
    search.oninput = year.onchange = () => render();
    get('reset').onclick = () => { search.value = year.value = ''; render(); search.focus(); };
    more.onclick = () => render(true);
    render();
  }
  async function load(url) {
    try {
      const response = await fetch(url, {referrerPolicy: 'no-referrer'});
      if (response.ok) show(await response.json());
    } catch { /* The bundled list and static bibliography link remain available. */ }
  }
  load('assets/cvmedlab/publications.json');
  load(base);
})();
