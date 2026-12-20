(() => {
  const recent = document.getElementById('recent-papers');
  const list = document.getElementById('paper-list');
  if (!list && !recent) return;
  const base = 'https://raw.githubusercontent.com/cvmedlab/cvmedlab.github.io/publication-data/publications.json';
  const pubmed = p => 'https://pubmed.ncbi.nlm.nih.gov/' + p.id + '/';
  // DOI-only records. Prefer the indexed citation when PubMed catches up.
  const supplements = [
    {
      title: 'Reducing hypertension with adults experiencing food insecurity in low-income communities: Identifying intervention strategies and facilitators/barriers.',
      authors: ['Mullis MD', 'Staras SAS', 'McFarlane A', 'Hansen MD', 'Alacevich C',
                'Duncan G', 'Shelnutt KP', 'Bylund CL', 'Harrell G', 'Smith SM', 'Fisher CL'],
      journal: 'Journal of Agriculture, Food Systems, and Community Development',
      year: 2025,
      doi: '10.5304/jafscd.2025.151.003'
    },
    {
      title: 'Risk of Obstructive Sleep Apnea in Adults with Resistant Hypertension.',
      authors: ['Desai R', 'Park H', 'Brown JD', 'Smith SM'],
      journal: 'Pharmacoepidemiology',
      year: 2022,
      doi: '10.3390/pharma1010003'
    }
  ];
  function withSupplements(indexed) {
    const key = p => (p.doi || '').trim().toLowerCase().replace(/^(?:https?:\/\/(?:dx\.)?doi\.org\/|doi:\s*)/, '');
    const seen = new Set(indexed.map(key));
    const merged = indexed.slice();
    for (const p of supplements) {
      if (seen.has(key(p))) continue;
      seen.add(key(p));
      merged.push(p);
    }
    return merged.sort((a, b) => b.year - a.year);
  }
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
    title.append(node('a', p.title + (compact ? ' ↗' : ''), p.id ? pubmed(p) : 'https://doi.org/' + p.doi));
    if (compact) {
      article.append(node('small', p.journal + ' · ' + p.year), title);
    } else {
      const info = node('div', '');
      const byline = p.authors.length > 8 ? p.authors.slice(0, 6).join(', ') + ', et al.' : p.authors.join(', ');
      info.append(title, node('p', byline + ' · ' + p.journal));
      if (p.id) info.append(node('a', 'PubMed ↗', pubmed(p)));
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
    const papers = withSupplements(data.papers);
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
