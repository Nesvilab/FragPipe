/* FragPipe documentation scripts.
 *
 * Plain JavaScript, no dependencies or build step. Every feature enhances
 * markup that already works without it:
 *   theme toggle, mobile navigation, table of contents with scroll tracking,
 *   heading links, callouts ("Note:" paragraphs), "What's new" boxes, screenshot
 *   frames and lightbox, copy buttons on code, table sorting and filtering,
 *   tabs, annotated screenshots (hotspots), section filters, and site search.
 */
(function () {
  'use strict';

  var doc = document;
  var root = doc.documentElement;
  var body = doc.body;
  var content = doc.getElementById('article');
  var baseurl = (body && body.getAttribute('data-baseurl')) || '';

  var ICONS = {
    link: '<path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/><path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/>',
    copy: '<rect x="9" y="9" width="13" height="13" rx="2" ry="2"/><path d="M5 15H4a2 2 0 0 1-2-2V4a2 2 0 0 1 2-2h9a2 2 0 0 1 2 2v1"/>',
    check: '<polyline points="20 6 9 17 4 12"/>',
    info: '<circle cx="12" cy="12" r="10"/><line x1="12" y1="16" x2="12" y2="12"/><line x1="12" y1="8" x2="12.01" y2="8"/>',
    alert: '<path d="M10.29 3.86L1.82 18a2 2 0 0 0 1.71 3h16.94a2 2 0 0 0 1.71-3L13.71 3.86a2 2 0 0 0-3.42 0z"/><line x1="12" y1="9" x2="12" y2="13"/><line x1="12" y1="17" x2="12.01" y2="17"/>',
    bulb: '<path d="M9 18h6"/><path d="M10 22h4"/><path d="M12 2a7 7 0 0 0-4 12.74V17h8v-2.26A7 7 0 0 0 12 2z"/>',
    star: '<polygon points="12 2 15.09 8.26 22 9.27 17 14.14 18.18 21.02 12 17.77 5.82 21.02 7 14.14 2 9.27 8.91 8.26 12 2"/>',
    zoom: '<circle cx="11" cy="11" r="8"/><line x1="21" y1="21" x2="16.65" y2="16.65"/><line x1="11" y1="8" x2="11" y2="14"/><line x1="8" y1="11" x2="14" y2="11"/>',
    search: '<circle cx="11" cy="11" r="8"/><line x1="21" y1="21" x2="16.65" y2="16.65"/>',
    x: '<line x1="18" y1="6" x2="6" y2="18"/><line x1="6" y1="6" x2="18" y2="18"/>',
    left: '<polyline points="15 18 9 12 15 6"/>',
    right: '<polyline points="9 18 15 12 9 6"/>',
    file: '<path d="M14 2H6a2 2 0 0 0-2 2v16a2 2 0 0 0 2 2h12a2 2 0 0 0 2-2V8z"/><polyline points="14 2 14 8 20 8"/>',
    hash: '<line x1="4" y1="9" x2="20" y2="9"/><line x1="4" y1="15" x2="20" y2="15"/><line x1="10" y1="3" x2="8" y2="21"/><line x1="16" y1="3" x2="14" y2="21"/>',
    arrow: '<line x1="5" y1="12" x2="19" y2="12"/><polyline points="12 5 19 12 12 19"/>'
  };
  function icon(name, extra) {
    return '<svg class="icon' + (extra ? ' ' + extra : '') + '" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">' + ICONS[name] + '</svg>';
  }
  function el(tag, attrs, html) {
    var e = doc.createElement(tag);
    if (attrs) for (var k in attrs) {
      if (k === 'class') e.className = attrs[k];
      else if (k === 'text') e.textContent = attrs[k];
      else e.setAttribute(k, attrs[k]);
    }
    if (html != null) e.innerHTML = html;
    return e;
  }
  function esc(s) {
    return String(s).replace(/[&<>"']/g, function (c) {
      return { '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c];
    });
  }
  function each(list, fn) { Array.prototype.forEach.call(list, fn); }
  function store(key, value) {
    try {
      if (value === undefined) return JSON.parse(localStorage.getItem(key));
      localStorage.setItem(key, JSON.stringify(value));
    } catch (e) { return null; }
  }
  function copyText(text) {
    if (navigator.clipboard && window.isSecureContext) return navigator.clipboard.writeText(text);
    return new Promise(function (resolve, reject) {
      var ta = el('textarea');
      ta.value = text;
      ta.style.position = 'fixed';
      ta.style.opacity = '0';
      body.appendChild(ta);
      ta.select();
      try { doc.execCommand('copy') ? resolve() : reject(); } catch (e) { reject(e); }
      body.removeChild(ta);
    });
  }
  // Query terms match at the start of a word: "dia" finds "DIA" and "diaPASEF", not "median".
  function termRegex(t) {
    var e = t.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    return new RegExp(/^[a-z0-9]/i.test(t) ? '(^|[^a-z0-9])' + e : e, 'i');
  }
  // Also splits camelCase words, so that "fragger" finds "MSFragger" and "quant" finds "IonQuant".
  function splitWords(t) { return t.replace(/([a-z0-9])([A-Z])/g, '$1 $2').replace(/([A-Z])([A-Z][a-z])/g, '$1 $2'); }
  function matcher(query) {
    var res = query.toLowerCase().split(/\s+/).filter(Boolean).map(termRegex);
    var fn = function (text, split) {
      if (split === undefined) split = splitWords(text);
      for (var i = 0; i < res.length; i++) if (!res[i].test(text) && !res[i].test(split)) return false;
      return true;
    };
    fn.size = res.length;
    return fn;
  }
  function topOffset() {
    var bar = doc.querySelector('.topbar');
    return (bar ? bar.offsetHeight : 60) + 16;
  }

  /* ---------- Theme ---------- */
  each(doc.querySelectorAll('.theme-toggle'), function (btn) {
    btn.addEventListener('click', function () {
      var next = root.getAttribute('data-theme') === 'dark' ? 'light' : 'dark';
      root.setAttribute('data-theme', next);
      try { localStorage.setItem('fp-theme', next); } catch (e) { /* private mode */ }
    });
  });

  /* ---------- Navigation pane ---------- */
  var sidebar = doc.getElementById('sidebar');
  var navToggle = doc.querySelector('.nav-toggle');
  var scrim = doc.querySelector('.sidebar-scrim');
  function setNav(open) {
    body.classList.toggle('nav-open', open);
    if (navToggle) navToggle.setAttribute('aria-expanded', open ? 'true' : 'false');
    if (scrim) scrim.hidden = !open;
  }
  if (navToggle) navToggle.addEventListener('click', function () { setNav(!body.classList.contains('nav-open')); });
  if (scrim) scrim.addEventListener('click', function () { setNav(false); });
  if (sidebar) {
    // Sections keep the open or closed state the reader gave them.
    var navState = store('fp-nav') || {};
    each(sidebar.querySelectorAll('details.nav-section'), function (d) {
      var key = d.getAttribute('data-section');
      if (!d.hasAttribute('data-current') && Object.prototype.hasOwnProperty.call(navState, key)) d.open = !!navState[key];
      d.addEventListener('toggle', function () {
        var s = store('fp-nav') || {};
        s[key] = d.open;
        store('fp-nav', s);
      });
    });
    var active = sidebar.querySelector('a.active');
    if (active) {
      var top = active.getBoundingClientRect().top - sidebar.getBoundingClientRect().top;
      if (top > sidebar.clientHeight - 80) sidebar.scrollTop = top - sidebar.clientHeight / 2;
    }
  }

  if (!content) return;
  var isHome = body.classList.contains('is-home');

  /* ---------- Callouts: paragraphs that start with **Note:** and similar ---------- */
  var CALLOUT_TYPES = { note: 'note', notes: 'note', important: 'important', tip: 'tip', tips: 'tip', warning: 'warning', caution: 'warning', attention: 'warning' };
  var CALLOUT_ICONS = { note: 'info', important: 'alert', tip: 'bulb', warning: 'alert' };
  each(content.querySelectorAll('p'), function (p) {
    var parent = p.parentElement;
    if (!parent || !(parent === content || parent.classList.contains('tab-panel') || parent.tagName === 'LI' || parent.tagName === 'BLOCKQUOTE')) return;
    if (parent.tagName === 'BLOCKQUOTE') return;
    var first = p.firstChild;
    while (first && first.nodeType === 3 && !first.textContent.trim()) first = first.nextSibling;
    if (!first || first.nodeType !== 1 || first.tagName !== 'STRONG') return;
    var label = first.textContent.trim();
    var m = label.match(/^(notes?|important|tips?|warning|caution|attention)\b(.*)$/i);
    if (!m) return;
    var rest = m[2].trim();
    if (rest && !/^(about|on|for|regarding|:|\()/i.test(rest)) return; // "Notes column" etc. are not callouts
    if (!/:$/.test(label) && !(first.nextSibling && /^\s*:/.test(first.nextSibling.textContent || ''))) return;
    var type = CALLOUT_TYPES[m[1].toLowerCase()];
    var box = el('div', { class: 'callout ' + type, role: 'note' });
    box.appendChild(el('span', { class: 'callout-icon' }, icon(CALLOUT_ICONS[type])));
    var lab = label.replace(/:\s*$/, '');
    first.remove();
    var next = p.firstChild;
    if (next && next.nodeType === 3) next.textContent = next.textContent.replace(/^\s*:?\s*/, '');
    box.appendChild(el('span', { class: 'callout-label', text: lab }));
    p.parentNode.insertBefore(box, p);
    box.appendChild(p);
  });

  /* ---------- "What's new" boxes ---------- */
  each(content.querySelectorAll('blockquote'), function (bq) {
    var p = bq.firstElementChild;
    if (!p || p.tagName !== 'P') return;
    var strong = p.querySelector('strong');
    if (!strong || !/^what.s new/i.test(strong.textContent.trim())) return;
    var title = strong.textContent.trim();
    var sub = p.textContent.replace(strong.textContent, '').trim().replace(/^\(|\)$/g, '');
    var det = el('details', { class: 'whatsnew' });
    var sum = el('summary', null,
      '<span class="whatsnew-badge">New</span><span class="whatsnew-title">' + esc(title) +
      (sub ? '<small>' + esc(sub) + '</small>' : '') + '</span>' +
      '<svg class="icon" viewBox="0 0 24 24" aria-hidden="true" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round">' + ICONS.right + '</svg>');
    det.appendChild(sum);
    var inner = el('div', { class: 'whatsnew-body' });
    p.remove();
    while (bq.firstChild) inner.appendChild(bq.firstChild);
    det.appendChild(inner);
    bq.parentNode.replaceChild(det, bq);
  });

  /* ---------- Tabs ---------- */
  var tabCounter = 0;
  function initTabs(box) {
    var panels = Array.prototype.filter.call(box.children, function (c) { return c.classList.contains('tab-panel'); });
    if (!panels.length) return;
    var list = el('div', { class: 'tabs-list', role: 'tablist' });
    if (box.getAttribute('data-label')) list.setAttribute('aria-label', box.getAttribute('data-label'));
    var buttons = panels.map(function (panel, i) {
      var id = 'tabs' + (++tabCounter);
      var btn = el('button', { type: 'button', role: 'tab', id: id + '-tab', 'aria-controls': id + '-panel', 'aria-selected': 'false', tabindex: '-1' });
      var ic = panel.getAttribute('data-icon');
      btn.innerHTML = (ic ? '<img src="' + esc(ic) + '" alt="" width="16" height="16">' : '') + '<span>' + esc(panel.getAttribute('data-label') || ('Tab ' + (i + 1))) + '</span>';
      panel.id = id + '-panel';
      panel.setAttribute('role', 'tabpanel');
      panel.setAttribute('aria-labelledby', btn.id);
      panel.setAttribute('tabindex', '0');
      btn.addEventListener('click', function () { select(i, true); });
      btn.addEventListener('keydown', function (e) {
        var k = e.key, j = null;
        if (k === 'ArrowRight') j = (i + 1) % panels.length;
        else if (k === 'ArrowLeft') j = (i - 1 + panels.length) % panels.length;
        else if (k === 'Home') j = 0;
        else if (k === 'End') j = panels.length - 1;
        if (j !== null) { e.preventDefault(); select(j, true); buttons[j].focus(); }
      });
      list.appendChild(btn);
      return btn;
    });
    function select(i, user) {
      buttons.forEach(function (b, j) {
        b.setAttribute('aria-selected', j === i ? 'true' : 'false');
        b.tabIndex = j === i ? 0 : -1;
        panels[j].hidden = j !== i;
      });
      if (user) {
        var r = buttons[i].getBoundingClientRect(), lr = list.getBoundingClientRect();
        if (r.left < lr.left || r.right > lr.right) list.scrollLeft += r.left - lr.left - 24;
      }
    }
    box.insertBefore(list, box.firstChild);
    var start = 0;
    panels.forEach(function (p, i) { if (p.hasAttribute('data-default')) start = i; });
    select(start, false);
    box._selectPanel = function (panel) { var i = panels.indexOf(panel); if (i >= 0) select(i, false); };
  }
  each(content.querySelectorAll('.tabs'), initTabs);
  function revealTarget(target) {
    // Opens the tab and the "What's new" box that hold an element, so links to it work.
    for (var n = target; n && n !== content; n = n.parentElement) {
      if (n.classList && n.classList.contains('tab-panel') && n.parentElement && n.parentElement._selectPanel) n.parentElement._selectPanel(n);
      if (n.tagName === 'DETAILS') n.open = true;
    }
  }

  /* ---------- Section filter (e.g. the list of workflows) ---------- */
  each(content.querySelectorAll('.section-filter'), function (box) {
    var level = parseInt(box.getAttribute('data-level') || '3', 10);
    var unitTag = 'H' + level, groupTag = 'H' + (level - 1);
    var groups = [], cur = null, unit = null;
    var node = box.nextSibling;
    var nodes = [];
    while (node) { nodes.push(node); node = node.nextSibling; }
    nodes.forEach(function (n) {
      if (n.nodeType !== 1) { if (unit) unit.el.appendChild(n); else if (cur) cur.intro.appendChild(n); return; }
      if (n.tagName === groupTag) {
        cur = { title: n.textContent.trim(), el: el('section', { class: 'filter-group' }), intro: el('div', { class: 'filter-intro' }), units: [] };
        n.parentNode.insertBefore(cur.el, n);
        cur.el.appendChild(n);
        cur.el.appendChild(cur.intro);
        groups.push(cur);
        unit = null;
      } else if (n.tagName === unitTag && cur) {
        unit = { el: el('div', { class: 'filter-unit' }), title: n.textContent.trim() };
        cur.el.appendChild(unit.el);
        unit.el.appendChild(n);
        cur.units.push(unit);
      } else if (/^H[1-6]$/.test(n.tagName) && parseInt(n.tagName.charAt(1), 10) < level - 1) {
        cur = null; unit = null; // a higher heading ends the filtered part
      } else if (unit) unit.el.appendChild(n);
      else if (cur) cur.intro.appendChild(n);
    });
    groups = groups.filter(function (g) { return g.units.length; });
    var total = groups.reduce(function (a, g) { return a + g.units.length; }, 0);
    if (!total) return;
    var noun = box.getAttribute('data-noun') || 'items';
    var bar = el('div', { class: 'filterbar' });
    bar.innerHTML = '<label class="filter-input">' + icon('search') + '<span class="visually-hidden">Filter</span><input type="search" autocomplete="off" placeholder="' + esc(box.getAttribute('data-placeholder') || 'Filter…') + '"></label><span class="filter-count" aria-live="polite"></span>';
    var chips = el('div', { class: 'chips', role: 'group', 'aria-label': 'Category' });
    var chipAll = el('button', { type: 'button', class: 'chip', 'aria-pressed': 'true', text: 'All' });
    chips.appendChild(chipAll);
    groups.forEach(function (g) {
      g.chip = el('button', { type: 'button', class: 'chip', 'aria-pressed': 'false', text: g.title.replace(/\s*\(.*\)\s*$/, '') });
      chips.appendChild(g.chip);
    });
    bar.appendChild(chips);
    var empty = el('p', { class: 'filter-empty', hidden: '' }, 'No ' + esc(noun) + ' match the filter.');
    box.appendChild(bar);
    box.appendChild(empty);
    var input = bar.querySelector('input'), count = bar.querySelector('.filter-count');
    var chosen = null;
    function apply() {
      var match = matcher(input.value);
      var shown = 0, filtering = match.size || chosen;
      groups.forEach(function (g) {
        var vis = 0;
        var inGroup = !chosen || chosen === g;
        g.units.forEach(function (u) {
          var ok = inGroup && match(u.el.textContent);
          u.el.classList.toggle('is-filtered-out', !ok);
          if (ok) vis++;
        });
        g.el.classList.toggle('is-filtered-out', !vis);
        g.intro.classList.toggle('is-filtered-out', !!filtering);
        shown += vis;
      });
      count.textContent = filtering ? shown + ' of ' + total + ' ' + noun : total + ' ' + noun;
      empty.hidden = shown > 0;
    }
    input.addEventListener('input', apply);
    chipAll.addEventListener('click', function () { chosen = null; press(chipAll); apply(); });
    groups.forEach(function (g) { g.chip.addEventListener('click', function () { chosen = chosen === g ? null : g; press(chosen ? g.chip : chipAll); apply(); }); });
    function press(c) { each(chips.children, function (b) { b.setAttribute('aria-pressed', b === c ? 'true' : 'false'); }); }
    apply();
  });

  /* ---------- Paper collections: one card per paper, and a filter ----------
     Markup: <div class="paper-list"></div> before the papers. Each paper is a
     paragraph "**Title**<br>Authors; *Journal*. Year.<br>[doi](doi)" followed by
     its description, and papers are separated by --- lines. */
  each(content.querySelectorAll('.paper-list'), function (box) {
    var nodes = [], node = box.nextSibling;
    while (node) { nodes.push(node); node = node.nextSibling; }
    var papers = [], groups = [], cur = null, paper = null;
    nodes.forEach(function (n) {
      if (n.nodeType !== 1) { if (paper) paper.el.appendChild(n); return; }
      if (n.tagName === 'HR') { n.parentNode.removeChild(n); paper = null; return; }
      if (/^H[1-3]$/.test(n.tagName)) {
        cur = { title: n.textContent.trim(), head: n, papers: [] };
        groups.push(cur);
        paper = null;
        return;
      }
      if (n.tagName === 'P' && n.firstChild && n.firstChild.nodeName === 'STRONG') {
        paper = { el: el('article', { class: 'paper' }), group: cur };
        n.parentNode.insertBefore(paper.el, n);
        paper.el.appendChild(n);
        decoratePaper(n);
        papers.push(paper);
        if (cur) cur.papers.push(paper);
        return;
      }
      if (paper) paper.el.appendChild(n);
    });
    if (!papers.length) return;
    groups = groups.filter(function (g) { return g.papers.length; });

    var noun = box.getAttribute('data-noun') || 'papers';
    var bar = el('div', { class: 'filterbar' });
    bar.innerHTML = '<label class="filter-input">' + icon('search') + '<span class="visually-hidden">Filter</span><input type="search" autocomplete="off" placeholder="Filter by title, author, journal, or topic…"></label><span class="filter-count" aria-live="polite"></span>';
    var chips = null, chipAll = null, chosen = null;
    if (groups.length > 1) {
      chips = el('div', { class: 'chips', role: 'group', 'aria-label': 'Topic' });
      chipAll = el('button', { type: 'button', class: 'chip', 'aria-pressed': 'true', text: 'All' });
      chips.appendChild(chipAll);
      groups.forEach(function (g) {
        g.chip = el('button', { type: 'button', class: 'chip', 'aria-pressed': 'false', text: g.title });
        chips.appendChild(g.chip);
      });
      bar.appendChild(chips);
    }
    var empty = el('p', { class: 'filter-empty', hidden: '' }, 'No ' + esc(noun) + ' match the filter.');
    box.appendChild(bar);
    box.appendChild(empty);
    var input = bar.querySelector('input'), count = bar.querySelector('.filter-count');
    papers.forEach(function (p) { p.text = p.el.textContent; });
    function apply() {
      var match = matcher(input.value), shown = 0;
      papers.forEach(function (p) {
        var ok = (!chosen || p.group === chosen) && match(p.text);
        p.el.classList.toggle('is-filtered-out', !ok);
        if (ok) shown++;
      });
      groups.forEach(function (g) {
        g.head.classList.toggle('is-filtered-out', !g.papers.some(function (p) { return !p.el.classList.contains('is-filtered-out'); }));
      });
      var filtering = match.size || chosen;
      count.textContent = filtering ? shown + ' of ' + papers.length + ' ' + noun : papers.length + ' ' + noun;
      empty.hidden = shown > 0;
    }
    function press(c) { each(chips.children, function (b) { b.setAttribute('aria-pressed', b === c ? 'true' : 'false'); }); }
    input.addEventListener('input', apply);
    if (chips) {
      chipAll.addEventListener('click', function () { chosen = null; press(chipAll); apply(); });
      groups.forEach(function (g) { g.chip.addEventListener('click', function () { chosen = chosen === g ? null : g; press(chosen ? g.chip : chipAll); apply(); }); });
    }
    apply();
  });
  function decoratePaper(p) {
    // Split the first paragraph at its line breaks: title, authors and journal, DOI.
    var parts = [[]];
    each(Array.prototype.slice.call(p.childNodes), function (c) {
      if (c.nodeName === 'BR') parts.push([]); else parts[parts.length - 1].push(c);
    });
    var link = p.querySelector('a[href*="doi.org"], a[href]');
    if (parts.length < 2) { p.classList.add('paper-head'); return; }
    var title = el('p', { class: 'paper-title' });
    var strong = parts[0][0];
    if (link) {
      var a = el('a', { href: link.getAttribute('href') });
      a.textContent = strong.textContent.trim();
      title.appendChild(a);
    } else title.textContent = strong.textContent.trim();
    var metaNodes = parts[1];
    var em = null;
    metaNodes.forEach(function (c) { if (!em && c.nodeName === 'EM') em = c; });
    var before = [], after = [], seen = false;
    metaNodes.forEach(function (c) { if (c === em) seen = true; else (seen ? after : before).push(c.textContent); });
    var authors = before.join('').replace(/[\s;,]+$/, '').trim();
    var year = ((em ? after.join('') : authors).match(/\b(19|20)\d{2}\b/) || [''])[0];
    var meta = el('p', { class: 'paper-meta' });
    if (em) meta.appendChild(el('span', { class: 'paper-journal', text: em.textContent.replace(/[.\s]+$/, '') }));
    if (year) meta.appendChild(el('span', { class: 'paper-year', text: year }));
    if (link) {
      var doiLink = el('a', { class: 'paper-doi', href: link.getAttribute('href') });
      doiLink.textContent = link.getAttribute('href').replace(/^https?:\/\/(dx\.)?doi\.org\//, 'doi:');
      meta.appendChild(doiLink);
    }
    var au = el('p', { class: 'paper-authors', title: em ? authors : '' , text: em ? authors : before.join('').trim() });
    au.addEventListener('click', function () { au.classList.toggle('expanded'); });
    var frag = doc.createDocumentFragment();
    frag.appendChild(title);
    frag.appendChild(meta);
    if (au.textContent) frag.appendChild(au);
    p.parentNode.replaceChild(frag, p);
  }

  /* ---------- Heading links ---------- */
  each(content.querySelectorAll('h2[id], h3[id], h4[id]'), function (h) {
    if (h.closest('.section-card, .hs-legend, .home-panel')) return;
    var a = el('a', { class: 'heading-anchor', href: '#' + h.id, 'aria-label': 'Copy the link to this section', title: 'Copy the link to this section' }, icon('hash'));
    a.addEventListener('click', function (e) {
      e.preventDefault();
      var url = location.href.split('#')[0] + '#' + h.id;
      history.replaceState(null, '', '#' + h.id);
      h.scrollIntoView({ behavior: 'smooth', block: 'start' });
      copyText(url).then(function () {
        a.classList.add('copied');
        a.innerHTML = icon('check');
        setTimeout(function () { a.classList.remove('copied'); a.innerHTML = icon('hash'); }, 1400);
      }, function () {});
    });
    h.insertBefore(a, h.firstChild);
  });

  /* ---------- Table of contents ---------- */
  var tocNav = doc.getElementById('toc');
  if (tocNav && !isHome) {
    var heads = Array.prototype.filter.call(content.querySelectorAll('h2[id], h3[id]'), function (h) {
      return !h.closest('.tab-panel, .section-card, .callout, .whatsnew, .hs-legend');
    });
    var h3count = heads.filter(function (h) { return h.tagName === 'H3'; }).length;
    if (h3count > 32) heads = heads.filter(function (h) { return h.tagName === 'H2'; });
    var tocAside = tocNav.closest('.toc');
    if (heads.length < 2) {
      if (tocAside) tocAside.hidden = true;
    } else {
      var ul = el('ul'), sub = null, links = [];
      heads.forEach(function (h) {
        var li = el('li');
        var a = el('a', { href: '#' + h.id });
        // Let file names such as combined_modified_peptide.tsv wrap at _ and .
        a.innerHTML = esc(h.textContent.trim()).replace(/([_.\/])(?=\w)/g, '$1<wbr>');
        li.appendChild(a);
        links.push({ a: a, h: h });
        if (h.tagName === 'H3' && ul.lastElementChild) {
          if (!sub || sub.parentElement !== ul.lastElementChild) { sub = el('ul'); ul.lastElementChild.appendChild(sub); }
          sub.appendChild(li);
        } else { ul.appendChild(li); sub = null; }
      });
      tocNav.appendChild(ul);
      // Small screens: an "On this page" box at the top of the page.
      if (heads.length >= 3) {
        var mob = el('details', { class: 'toc-mobile' });
        mob.appendChild(el('summary', null, 'On this page'));
        var mnav = el('nav', { class: 'toc-list', 'aria-label': 'On this page' });
        mnav.appendChild(ul.cloneNode(true));
        mob.appendChild(mnav);
        mnav.addEventListener('click', function (e) { if (e.target.tagName === 'A') mob.open = false; });
        var h1 = content.querySelector('h1');
        var after = h1 ? h1.nextElementSibling : null;
        if (after && after.tagName === 'P') after = after.nextElementSibling;
        content.insertBefore(mob, after || content.firstChild);
      }
      var current = null, ticking = false;
      var spy = function () {
        ticking = false;
        var y = topOffset() + 24, hit = links[0];
        for (var i = 0; i < links.length; i++) {
          if (links[i].h.offsetParent === null) continue;
          if (links[i].h.getBoundingClientRect().top <= y) hit = links[i]; else break;
        }
        if ((window.innerHeight + window.scrollY) >= doc.documentElement.scrollHeight - 4) hit = links[links.length - 1];
        if (hit !== current) {
          if (current) current.a.classList.remove('active');
          current = hit;
          current.a.classList.add('active');
          var box = tocAside;
          if (box && box.scrollHeight > box.clientHeight) {
            var t = current.a.offsetTop;
            if (t < box.scrollTop + 40 || t > box.scrollTop + box.clientHeight - 60) box.scrollTop = t - box.clientHeight / 3;
          }
        }
      };
      window.addEventListener('scroll', function () { if (!ticking) { ticking = true; requestAnimationFrame(spy); } }, { passive: true });
      window.addEventListener('resize', spy);
      spy();
    }
  }
  each(doc.querySelectorAll('[data-scroll-top]'), function (a) {
    a.addEventListener('click', function (e) { e.preventDefault(); window.scrollTo({ top: 0, behavior: 'smooth' }); history.replaceState(null, '', location.pathname + location.search); });
  });

  /* ---------- Screenshots: frames and lightbox ---------- */
  var gallery = [];
  function zoomable(img, frame) {
    gallery.push(img);
    frame.addEventListener('click', function (e) { e.preventDefault(); openLightbox(gallery.indexOf(img)); });
  }
  each(content.querySelectorAll('img'), function (img) {
    if (img.closest('.hotspots, .hero, .tabs-list, .section-card, a, table, .no-zoom, .hero-badges')) return;
    if (/shields\.io|badge/i.test(img.getAttribute('src') || '')) return;
    var p = img.parentElement;
    var onlyImages = p && p.tagName === 'P' && Array.prototype.every.call(p.childNodes, function (n) {
      return (n.nodeType === 3 && !n.textContent.trim()) || (n.nodeType === 1 && (n.tagName === 'IMG' || n.tagName === 'BR'));
    });
    if (!onlyImages) {
      // Small images in running text (icons) stay inline; larger ones get a frame.
      var w = parseFloat(img.getAttribute('width')) || img.naturalWidth || 0;
      if (w && w < 100) img.classList.add('inline-img');
      else makeFrame(img).classList.add('inline-frame');
      return;
    }
    if (p._figure) { p._figure.appendChild(makeFrame(img)); p._figure.classList.add('multi'); return; }
    var fig = el('figure', { class: 'shot' });
    p.parentNode.insertBefore(fig, p);
    p._figure = fig;
    fig.appendChild(makeFrame(img));
    var cap = img.getAttribute('title') || img.getAttribute('alt') || '';
    if (cap && !/\.(png|jpe?g|gif|svg)$/i.test(cap) && cap.length > 3) fig.appendChild(el('figcaption', { text: cap }));
    // The paragraph is removed once all its images have moved.
    setTimeout(function () { if (p.parentNode && !p.querySelector('img') && !p.textContent.trim()) p.remove(); }, 0);
  });
  function makeFrame(img) {
    var frame = el('button', { type: 'button', class: 'shot-frame', 'aria-label': 'Enlarge the image' + (img.alt ? ': ' + img.alt : '') });
    img.parentNode.insertBefore(frame, img);
    frame.appendChild(img);
    frame.appendChild(el('span', { class: 'shot-zoom-hint', 'aria-hidden': 'true' }, icon('zoom')));
    if (img.getAttribute('width')) frame.style.width = img.getAttribute('width') + 'px';
    zoomable(img, frame);
    return frame;
  }

  var lb = null, lbIndex = 0;
  function openLightbox(i) {
    if (!lb) {
      lb = el('div', { class: 'lightbox', role: 'dialog', 'aria-modal': 'true', 'aria-label': 'Image viewer', hidden: '' });
      lb.innerHTML = '<div class="lightbox-bar"><span class="lightbox-caption"></span><span class="lightbox-count"></span>' +
        '<a class="icon-btn lightbox-open" target="_blank" rel="noopener" title="Open the image in a new tab" aria-label="Open the image in a new tab">' + icon('file') + '</a>' +
        '<button type="button" class="icon-btn lightbox-close" aria-label="Close" title="Close (Esc)">' + icon('x') + '</button></div>' +
        '<div class="lightbox-stage"><img alt=""></div>' +
        '<button type="button" class="lightbox-nav prev" aria-label="Previous image">' + icon('left') + '</button>' +
        '<button type="button" class="lightbox-nav next" aria-label="Next image">' + icon('right') + '</button>';
      body.appendChild(lb);
      lb.querySelector('.lightbox-close').addEventListener('click', closeLightbox);
      lb.querySelector('.prev').addEventListener('click', function () { showImage(lbIndex - 1); });
      lb.querySelector('.next').addEventListener('click', function () { showImage(lbIndex + 1); });
      var stage = lb.querySelector('.lightbox-stage');
      stage.addEventListener('click', function (e) {
        if (e.target === stage) { closeLightbox(); return; }
        if (e.target.tagName === 'IMG') toggleZoom(e);
      });
      doc.addEventListener('keydown', function (e) {
        if (lb.hidden) return;
        if (e.key === 'Escape') closeLightbox();
        else if (e.key === 'ArrowLeft') showImage(lbIndex - 1);
        else if (e.key === 'ArrowRight') showImage(lbIndex + 1);
      });
    }
    lb.hidden = false;
    body.classList.add('no-scroll');
    showImage(i);
    lb.querySelector('.lightbox-close').focus();
  }
  function showImage(i) {
    if (!gallery.length) return;
    lbIndex = (i + gallery.length) % gallery.length;
    var src = gallery[lbIndex];
    var img = lb.querySelector('.lightbox-stage img');
    lb.classList.remove('zoomed');
    img.style.width = '';
    img.src = src.currentSrc || src.src;
    img.alt = src.alt || '';
    var fig = src.closest('figure');
    var cap = fig && fig.querySelector('figcaption');
    var heading = nearestHeading(src);
    lb.querySelector('.lightbox-caption').textContent = (cap && cap.textContent) || src.alt || heading || '';
    lb.querySelector('.lightbox-count').textContent = gallery.length > 1 ? (lbIndex + 1) + ' / ' + gallery.length : '';
    lb.querySelector('.lightbox-open').href = img.src;
    each(lb.querySelectorAll('.lightbox-nav'), function (b) { b.hidden = gallery.length < 2; });
  }
  function nearestHeading(node) {
    var all = content.querySelectorAll('h2, h3, h4'), found = '';
    for (var i = 0; i < all.length; i++) {
      if (all[i].compareDocumentPosition(node) & Node.DOCUMENT_POSITION_FOLLOWING) found = all[i].textContent.trim();
      else break;
    }
    return found;
  }
  function toggleZoom(e) {
    var img = e.target, stage = img.parentElement;
    if (lb.classList.contains('zoomed')) { lb.classList.remove('zoomed'); img.style.width = ''; return; }
    var shown = img.getBoundingClientRect();
    var fx = (e.clientX - shown.left) / shown.width, fy = (e.clientY - shown.top) / shown.height;
    var w = Math.max(img.naturalWidth, shown.width * 1.8);
    lb.classList.add('zoomed');
    img.style.width = w + 'px';
    stage.scrollLeft = fx * w - stage.clientWidth / 2;
    stage.scrollTop = fy * (w * img.naturalHeight / img.naturalWidth) - stage.clientHeight / 2;
  }
  function closeLightbox() {
    lb.hidden = true;
    body.classList.remove('no-scroll');
  }

  /* ---------- Annotated screenshots (hotspots) ---------- */
  each(content.querySelectorAll('figure.hotspots'), function (fig) {
    var img = fig.querySelector('img');
    var legend = fig.querySelector('.hs-legend');
    if (!img || !legend) return;
    var size = (fig.getAttribute('data-size') || '').split('x');
    var W = parseFloat(size[0]) || img.naturalWidth || parseFloat(img.getAttribute('width')) || 1;
    var H = parseFloat(size[1]) || img.naturalHeight || parseFloat(img.getAttribute('height')) || 1;
    var stage = el('div', { class: 'hs-stage' });
    fig.insertBefore(stage, fig.firstChild);
    stage.appendChild(img);
    var zoom = el('button', { type: 'button', class: 'shot-zoom-hint', 'aria-label': 'Enlarge the image', title: 'Enlarge the image' }, icon('zoom'));
    zoom.style.zIndex = 3;
    stage.appendChild(zoom);
    gallery.push(img);
    zoom.addEventListener('click', function () { openLightbox(gallery.indexOf(img)); });
    stage.addEventListener('mouseenter', function () { zoom.style.opacity = 1; });
    stage.addEventListener('mouseleave', function () { zoom.style.opacity = ''; });
    var items = Array.prototype.slice.call(legend.children);
    var pinned = -1;
    var spots = items.map(function (li, i) {
      var b = (li.getAttribute('data-box') || '0,0,0,0').split(',').map(parseFloat);
      var box = el('div', { class: 'hs-box' });
      box.style.left = (b[0] / W * 100) + '%';
      box.style.top = (b[1] / H * 100) + '%';
      box.style.width = (b[2] / W * 100) + '%';
      box.style.height = (b[3] / H * 100) + '%';
      stage.appendChild(box);
      var at = (li.getAttribute('data-marker') || '').split(',').map(parseFloat);
      var mx = isNaN(at[0]) ? b[0] : at[0], my = isNaN(at[1]) ? b[1] : at[1];
      var title = (li.querySelector('strong') || li).textContent.trim();
      var marker = el('button', { type: 'button', class: 'hs-marker', 'aria-label': (i + 1) + ': ' + title, title: title, text: String(i + 1) });
      marker.style.left = (mx / W * 100) + '%';
      marker.style.top = (my / H * 100) + '%';
      stage.appendChild(marker);
      var bodySpan = el('span', { class: 'hs-body' });
      while (li.firstChild) bodySpan.appendChild(li.firstChild);
      li.appendChild(el('span', { class: 'hs-num', 'aria-hidden': 'true', text: String(i + 1) }));
      li.appendChild(bodySpan);
      li.tabIndex = 0;
      marker.addEventListener('mouseenter', function () { show(i); });
      marker.addEventListener('focus', function () { show(i); });
      marker.addEventListener('mouseleave', function () { show(pinned); });
      marker.addEventListener('blur', function () { show(pinned); });
      marker.addEventListener('click', function () { pin(i); });
      li.addEventListener('mouseenter', function () { show(i); });
      li.addEventListener('mouseleave', function () { show(pinned); });
      li.addEventListener('focus', function () { show(i); });
      li.addEventListener('blur', function () { show(pinned); });
      li.addEventListener('click', function () { pin(i); });
      li.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); pin(i); } });
      return { box: box, marker: marker, li: li };
    });
    function show(i) {
      stage.classList.toggle('has-active', i >= 0);
      spots.forEach(function (s, j) {
        s.box.classList.toggle('active', j === i);
        s.marker.classList.toggle('active', j === i);
        s.li.classList.toggle('active', j === i);
      });
    }
    function pin(i) { pinned = pinned === i ? -1 : i; show(pinned); }
    if (!fig.querySelector('.hs-hint')) {
      var hint = el('p', { class: 'hs-hint', text: 'Point to a number or a step to highlight it in the screenshot.' });
      legend.parentNode.insertBefore(hint, legend.nextSibling);
    }
  });

  /* ---------- Code blocks: language label and copy button ---------- */
  each(content.querySelectorAll('div.highlighter-rouge, pre'), function (block) {
    if (block.tagName === 'PRE' && block.closest('div.highlighter-rouge')) return;
    var pre = block.tagName === 'PRE' ? block : block.querySelector('pre');
    if (!pre) return;
    var holder = block;
    if (block.tagName === 'PRE') {
      holder = el('div', { class: 'highlighter-rouge' });
      block.parentNode.insertBefore(holder, block);
      holder.appendChild(block);
    }
    var m = (holder.className || '').match(/language-([\w+-]+)/);
    if (m && m[1] !== 'plaintext' && m[1] !== 'text') holder.appendChild(el('span', { class: 'code-lang', text: m[1] }));
    var btn = el('button', { type: 'button', class: 'copy-btn', 'aria-label': 'Copy the code' }, icon('copy') + '<span>Copy</span>');
    btn.addEventListener('click', function () {
      copyText(pre.innerText.replace(/\n$/, '')).then(function () {
        btn.classList.add('copied');
        btn.innerHTML = icon('check') + '<span>Copied</span>';
        setTimeout(function () { btn.classList.remove('copied'); btn.innerHTML = icon('copy') + '<span>Copy</span>'; }, 1500);
      }, function () {});
    });
    holder.appendChild(btn);
  });

  /* ---------- Tables ---------- */
  var CHECK = /^[✔✓✅]️?$/;
  var TAG_HUES = [212, 352, 145, 35, 270, 185, 20, 300];
  each(content.querySelectorAll('table'), function (table) {
    if (table.closest('.no-enhance')) return;
    var rows = table.tBodies[0] ? Array.prototype.slice.call(table.tBodies[0].rows) : [];
    // Compatibility matrices: check marks become badges.
    var checkCols = {};
    rows.forEach(function (r) { each(r.cells, function (c, i) { if (CHECK.test(c.textContent.trim())) checkCols[i] = true; }); });
    if (Object.keys(checkCols).length) {
      table.classList.add('matrix');
      rows.forEach(function (r) {
        each(r.cells, function (c, i) {
          if (!checkCols[i]) return;
          c.classList.add('matrix-cell');
          var t = c.textContent.trim();
          if (CHECK.test(t)) c.innerHTML = '<span class="check-mark" title="Supported">' + icon('check') + '<span class="visually-hidden">Yes</span></span>';
          else if (!t) c.innerHTML = '<span class="no-mark" aria-label="No">–</span>';
        });
      });
      each(table.querySelectorAll('thead th'), function (th, i) { if (checkCols[i]) th.style.textAlign = 'center'; });
    }
    // Experiment and bioreplicate columns: one color per value, so the groups stand out.
    if (table.tHead && table.tHead.rows[0]) {
      var tagged = 0;
      each(table.tHead.rows[0].cells, function (th, col) {
        if (!/^(experiment|bioreplicate|plex|condition)\b/i.test(th.textContent.trim())) return;
        var values = [], offset = 4 * tagged++;
        rows.forEach(function (r) {
          var c = r.cells[col], v = c && c.textContent.trim();
          if (!v || c.children.length) return;
          if (values.indexOf(v) < 0) values.push(v);
          c.innerHTML = '<span class="tag" style="--tag-h:' + TAG_HUES[(values.indexOf(v) + offset) % TAG_HUES.length] + '">' + esc(v) + '</span>';
        });
      });
    }
    // Long tables: filter box and sortable columns.
    if (rows.length >= 12 && table.tHead && !table.closest('.tab-panel') && !table.classList.contains('matrix')) {
      var tools = el('div', { class: 'table-tools' });
      tools.innerHTML = '<label class="filter-input">' + icon('search') + '<span class="visually-hidden">Filter the rows</span><input type="search" autocomplete="off" placeholder="Filter ' + rows.length + ' rows…"></label><span class="filter-count" aria-live="polite"></span>';
      table.parentNode.insertBefore(tools, table);
      var input = tools.querySelector('input'), count = tools.querySelector('.filter-count');
      input.addEventListener('input', function () {
        var match = matcher(input.value), n = 0;
        rows.forEach(function (r) {
          var ok = match(r.textContent);
          r.classList.toggle('is-hidden', !ok);
          if (ok) n++;
        });
        count.textContent = match.size ? n + ' of ' + rows.length + ' rows' : '';
      });
      var ths = table.tHead.rows[0] ? table.tHead.rows[0].cells : [];
      each(ths, function (th, col) {
        th.setAttribute('data-sortable', '');
        th.tabIndex = 0;
        th.title = 'Sort by this column';
        var sort = function () {
          var dir = th.getAttribute('data-sort') === 'asc' ? 'desc' : 'asc';
          each(ths, function (o) { o.removeAttribute('data-sort'); });
          th.setAttribute('data-sort', dir);
          var sorted = rows.slice().sort(function (a, b) {
            var x = (a.cells[col] || {}).textContent || '', y = (b.cells[col] || {}).textContent || '';
            return x.trim().localeCompare(y.trim(), undefined, { numeric: true, sensitivity: 'base' }) * (dir === 'asc' ? 1 : -1);
          });
          var tb = table.tBodies[0];
          sorted.forEach(function (r) { tb.appendChild(r); });
        };
        th.addEventListener('click', sort);
        th.addEventListener('keydown', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); sort(); } });
      });
    }
  });
  function fitTables() {
    each(content.querySelectorAll('table'), function (table) {
      var wrap = table.parentElement;
      if (wrap.classList.contains('table-scroll')) return;
      if (table.offsetWidth > wrap.clientWidth + 2) {
        var w = el('div', { class: 'table-scroll', tabindex: '0', role: 'region', 'aria-label': 'Table (scrolls sideways)' });
        wrap.insertBefore(w, table);
        w.appendChild(table);
      }
    });
  }
  fitTables();
  window.addEventListener('load', fitTables);

  /* ---------- Flow diagrams: stack the steps when they do not fit in a row ---------- */
  var flows = content.querySelectorAll('.flow');
  function fitFlow(flow) {
    var w = flow.clientWidth;
    if (!w || w === flow._fitWidth) return; // hidden (closed tab) or unchanged
    flow._fitWidth = w;
    flow.classList.remove('stacked');
    if (flow.scrollWidth > w + 1) flow.classList.add('stacked');
  }
  if (flows.length) {
    each(flows, fitFlow);
    if (window.ResizeObserver) {
      var flowObserver = new ResizeObserver(function (entries) {
        entries.forEach(function (e) { fitFlow(e.target); });
      });
      each(flows, function (f) { flowObserver.observe(f); });
    } else {
      window.addEventListener('resize', function () { each(flows, fitFlow); });
    }
  }

  /* ---------- Links to a section inside a closed tab or box ---------- */
  function goToHash() {
    if (!location.hash) return;
    var target = doc.getElementById(decodeURIComponent(location.hash.slice(1)));
    if (!target) return;
    revealTarget(target);
    target.scrollIntoView();
  }
  if (location.hash) {
    setTimeout(goToHash, 0);
    // Images above the target change the layout as they load.
    window.addEventListener('load', function () { if (window.scrollY > 0) goToHash(); });
  }
  window.addEventListener('hashchange', function () {
    var target = location.hash && doc.getElementById(decodeURIComponent(location.hash.slice(1)));
    if (target) revealTarget(target);
  });
  content.addEventListener('click', function (e) {
    var a = e.target.closest && e.target.closest('a[href*="#"]');
    if (!a || a.classList.contains('heading-anchor')) return;
    var url = new URL(a.href, location.href);
    if (url.pathname !== location.pathname || !url.hash) return;
    var target = doc.getElementById(decodeURIComponent(url.hash.slice(1)));
    if (target) revealTarget(target);
  });

  /* ---------- Search ---------- */
  var searchIndex = null, searchLoading = null, modal = null, results = [], selected = 0;
  var kbd = doc.querySelector('.search-kbd');
  if (kbd && /Mac|iPhone|iPad/.test(navigator.platform || navigator.userAgent)) kbd.textContent = '⌘ K';
  function loadIndex() {
    if (searchIndex) return Promise.resolve(searchIndex);
    if (!searchLoading) {
      searchLoading = fetch(baseurl + '/search.json').then(function (r) { return r.json(); }).then(function (data) {
        searchIndex = [];
        data.forEach(function (page) {
          (page.s || []).forEach(function (s) {
            searchIndex.push({
              page: page.t, url: page.u, head: s.h || page.t, anchor: s.a || '', lvl: s.l || 1,
              text: s.x || ''
            });
            var e = searchIndex[searchIndex.length - 1];
            var raw = (page.t || '') + ' \u0001 ' + (s.h || '') + ' \u0001 ' + (s.x || '');
            e.hay = raw.toLowerCase();
            e.split = splitWords(raw);
          });
        });
        return searchIndex;
      });
    }
    return searchLoading;
  }
  function buildModal() {
    modal = el('div', { class: 'search-modal', role: 'dialog', 'aria-modal': 'true', 'aria-label': 'Search the documentation', hidden: '' });
    modal.innerHTML = '<div class="search-panel"><div class="search-input-row">' + icon('search') +
      '<input type="search" placeholder="Search the documentation" autocomplete="off" spellcheck="false" aria-label="Search" aria-controls="search-results">' +
      '<button type="button" class="icon-btn" data-search-close aria-label="Close">' + icon('x') + '</button></div>' +
      '<div class="search-results" id="search-results" role="listbox"></div>' +
      '<div class="search-footer"><span><kbd>↑</kbd><kbd>↓</kbd> to choose</span><span><kbd>Enter</kbd> to open</span><span><kbd>Esc</kbd> to close</span></div></div>';
    body.appendChild(modal);
    var input = modal.querySelector('input');
    var timer = null;
    input.addEventListener('input', function () { clearTimeout(timer); timer = setTimeout(function () { runSearch(input.value); }, 60); });
    input.addEventListener('keydown', function (e) {
      if (e.key === 'ArrowDown') { e.preventDefault(); move(1); }
      else if (e.key === 'ArrowUp') { e.preventDefault(); move(-1); }
      else if (e.key === 'Enter') {
        var a = modal.querySelectorAll('.search-result')[selected];
        if (a) { e.preventDefault(); a.click(); }
      }
    });
    modal.addEventListener('click', function (e) {
      if (e.target === modal || e.target.closest('[data-search-close]')) closeSearch();
      var a = e.target.closest('.search-result');
      if (a) {
        var url = new URL(a.href, location.href);
        if (url.pathname === location.pathname) {
          closeSearch();
          var t = url.hash && doc.getElementById(decodeURIComponent(url.hash.slice(1)));
          if (t) revealTarget(t);
        }
      }
    });
    modal.addEventListener('mousemove', function (e) {
      var a = e.target.closest('.search-result');
      if (!a) return;
      var all = modal.querySelectorAll('.search-result');
      var i = Array.prototype.indexOf.call(all, a);
      if (i !== selected) { selected = i; markSelected(false); }
    });
  }
  function openSearch(prefill) {
    if (!modal) buildModal();
    modal.hidden = false;
    body.classList.add('no-scroll');
    setNav(false);
    var input = modal.querySelector('input');
    if (prefill) input.value = prefill;
    input.focus();
    input.select();
    loadIndex().then(function () { runSearch(input.value); }, function () {
      modal.querySelector('.search-results').innerHTML = '<p class="search-empty">The search index could not be loaded.</p>';
    });
    if (!input.value) runSearch('');
  }
  function closeSearch() {
    if (!modal) return;
    modal.hidden = true;
    body.classList.remove('no-scroll');
  }
  function runSearch(q) {
    var box = modal.querySelector('.search-results');
    q = q.trim();
    if (!q) {
      box.innerHTML = '<div class="search-group"><div class="search-group-title">Popular pages</div>' +
        [['Using FragPipe', '/docs/tutorial_fragpipe.html'], ['Built-in workflows', '/docs/tutorial_fragpipe_workflows.html'],
         ['Output files', '/docs/tutorial_fragpipe_outputs.html'], ['DIA analysis', '/docs/tutorial_DIA.html'],
         ['Label-free quantification', '/docs/tutorial_lfq.html'], ['Command line (headless)', '/docs/tutorial_headless.html']].map(function (p) {
          return '<a class="search-result" role="option" href="' + baseurl + p[1] + '"><span class="search-result-title">' + icon('file') + esc(p[0]) + '</span></a>';
        }).join('') + '</div>';
      selected = 0; markSelected(false);
      return;
    }
    if (!searchIndex) { box.innerHTML = '<p class="search-empty">Loading…</p>'; return; }
    var lower = q.toLowerCase();
    var terms = lower.split(/\s+/).filter(Boolean);
    var match = matcher(lower);
    var scored = [];
    searchIndex.forEach(function (s) {
      if (!match(s.hay, s.split)) return;
      var head = s.head.toLowerCase(), page = s.page.toLowerCase(), score = 0;
      terms.forEach(function (t) {
        if (head.indexOf(t) >= 0) score += 14 + (new RegExp('(^|[^a-z0-9])' + t.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).test(head) ? 6 : 0);
        if (page.indexOf(t) >= 0) score += 5;
        var c = 0, idx = s.text.toLowerCase().indexOf(t);
        while (idx >= 0 && c < 8) { c++; idx = s.text.toLowerCase().indexOf(t, idx + t.length); }
        score += c;
      });
      if (terms.length > 1 && head.indexOf(lower) >= 0) score += 25;
      else if (terms.length > 1 && s.text.toLowerCase().indexOf(lower) >= 0) score += 8;
      if (s.lvl <= 2) score += 1;
      scored.push({ s: s, score: score });
    });
    scored.sort(function (a, b) { return b.score - a.score; });
    scored = scored.slice(0, 40);
    if (!scored.length) {
      box.innerHTML = '<p class="search-empty">No results for “' + esc(q) + '”.</p>';
      results = [];
      return;
    }
    var order = [], groups = {};
    scored.forEach(function (r) {
      if (!groups[r.s.url]) { groups[r.s.url] = []; order.push(r.s.url); }
      groups[r.s.url].push(r);
    });
    var re = new RegExp('(' + terms.map(function (t) { return t.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); }).join('|') + ')', 'gi');
    box.innerHTML = order.map(function (url) {
      var g = groups[url];
      return '<div class="search-group"><div class="search-group-title">' + esc(g[0].s.page) + '</div>' + g.map(function (r) {
        var s = r.s, href = baseurl + s.url + (s.anchor ? '#' + s.anchor : '');
        return '<a class="search-result" role="option" href="' + esc(href) + '"><span class="search-result-title">' +
          (s.anchor ? icon('hash') : icon('file')) + highlight(s.head, re) + '</span>' +
          '<span class="search-result-snippet">' + highlight(snippet(s.text, terms), re) + '</span></a>';
      }).join('') + '</div>';
    }).join('');
    selected = 0;
    markSelected(false);
  }
  function snippet(text, terms) {
    if (!text) return '';
    var lower = text.toLowerCase(), pos = -1;
    for (var i = 0; i < terms.length && pos < 0; i++) pos = lower.indexOf(terms[i]);
    if (pos < 0) return text.slice(0, 180);
    var start = Math.max(0, pos - 60);
    if (start > 0) { var sp = text.indexOf(' ', start); if (sp > 0 && sp < pos) start = sp + 1; }
    return (start > 0 ? '… ' : '') + text.slice(start, start + 200) + (start + 200 < text.length ? ' …' : '');
  }
  function highlight(text, re) { return esc(text).replace(re, '<mark>$1</mark>'); }
  function move(d) {
    var all = modal.querySelectorAll('.search-result');
    if (!all.length) return;
    selected = (selected + d + all.length) % all.length;
    markSelected(true);
  }
  function markSelected(scroll) {
    var all = modal.querySelectorAll('.search-result');
    each(all, function (a, i) { a.setAttribute('aria-selected', i === selected ? 'true' : 'false'); });
    if (scroll && all[selected]) all[selected].scrollIntoView({ block: 'nearest' });
  }
  each(doc.querySelectorAll('[data-search-open]'), function (b) { b.addEventListener('click', function () { openSearch(); }); });
  doc.addEventListener('keydown', function (e) {
    var tag = (e.target.tagName || '').toLowerCase();
    var typing = tag === 'input' || tag === 'textarea' || e.target.isContentEditable;
    if ((e.ctrlKey || e.metaKey) && (e.key === 'k' || e.key === 'K')) { e.preventDefault(); openSearch(); }
    else if (e.key === '/' && !typing) { e.preventDefault(); openSearch(); }
    else if (e.key === 'Escape') { if (modal && !modal.hidden) closeSearch(); else if (body.classList.contains('nav-open')) setNav(false); }
  });
})();
