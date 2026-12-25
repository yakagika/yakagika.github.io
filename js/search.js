// サイト内検索. /search-index.json (src/SearchIndex.hs が作る) を, 検索を初めて開いたときに読み込み,
// 文字列の部分一致で探す. 日本語は語の区切りに頼ると複合語を取りこぼすので, 形態素には分けない.
(function () {
  'use strict';

  var PAGE_SIZE = 20;
  var STORE_KEY = 'site-search-query';
  var KINDS = [['/posts/', '記事'], ['/fields/', '参考資料'], ['/courses/', '講義'], ['/lectures/', '講義資料']];

  // 新しい講義のページと参考資料へ内容を移した旧ページ. 移った先を上に出す.
  var MOVED = /^\/lectures\/dsp\d+\.html$/;

  // 照合用の文字列. 全角の英数字と記号を半角にし, 小文字にそろえる.
  // 抜き出しの位置を元の文字列と共有するので, 文字数を変えない変換だけを行う.
  function fold(s) {
    return s
      .replace(/[\uFF01-\uFF5E]/g, function (c) { return String.fromCharCode(c.charCodeAt(0) - 0xFEE0); })
      .replace(/\u3000/g, ' ')
      .replace(/[A-Z]/g, function (c) { return c.toLowerCase(); });
  }

  // 検索語ごとの正規表現. 本文は「t 検定」のように英数字と和文の間に空白を入れるので,
  // 検索語のその位置では空白の有無を問わない.
  function termsOf(query) {
    return fold(query).split(/\s+/)
      .filter(function (t, i, all) { return t && all.indexOf(t) === i; })
      .map(function (t) {
        var source = t.split(/(?<=[!-~])(?=[^!-~])|(?<=[^!-~])(?=[!-~])/)
          .map(function (part) { return part.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); })
          .join(' ?');
        return new RegExp(source, 'g');
      });
  }

  // from 以降で最初に当たる位置と長さ. 無ければ null.
  function find(text, term, from) {
    term.lastIndex = from;
    var m = term.exec(text);
    return m && { at: m.index, len: m[0].length };
  }

  function countOf(text, term) {
    var m = text.match(term);
    return m ? m.length : 0;
  }

  function prepare(raw) {
    return raw.map(function (p) {
      return {
        url: p[0], title: p[1], titleKey: fold(p[1]),
        sections: p[2].map(function (s) {
          return { id: s[0], heading: s[1], body: s[2], headingKey: fold(s[1]), bodyKey: fold(s[2]) };
        })
      };
    });
  }

  // 全部の語を含むページを, 題名, 見出し, 本文の順に重く見て並べる. 行き先は一番よく合う節.
  function search(pages, query) {
    var terms = termsOf(query);
    if (!terms.length) return [];
    var hits = [];
    pages.forEach(function (page) {
      var found = terms.map(function (t) { return find(page.titleKey, t, 0) !== null; });
      var score = 0;
      terms.forEach(function (t, i) {
        if (found[i]) score += find(page.titleKey, t, 0).len === page.titleKey.length ? 200 : 100;
      });
      var best = null, bestScore = 0, inHeading = terms.map(function () { return false; });
      var counts = terms.map(function () { return 0; });
      page.sections.forEach(function (s) {
        var sectionScore = 0;
        terms.forEach(function (t, i) {
          var n = countOf(s.bodyKey, t);
          var h = find(s.headingKey, t, 0) !== null;
          if (h) inHeading[i] = true;
          if (h || n) { found[i] = true; sectionScore += 100; }
          sectionScore += (h ? 50 : 0) + Math.min(n, 10);
          counts[i] += n;
        });
        if (sectionScore > bestScore) { best = s; bestScore = sectionScore; }
      });
      if (found.indexOf(false) !== -1) return;
      terms.forEach(function (t, i) {
        score += (inHeading[i] ? 40 : 0) + 8 * Math.log(1 + counts[i]);
      });
      if (MOVED.test(page.url)) score /= 2;
      hits.push({ page: page, section: best || page.sections[0] || null, score: score });
    });
    return hits.sort(function (a, b) { return b.score - a.score; });
  }

  // 最初に語が現れる位置の前後を抜き出す.
  function snippet(section, terms) {
    var first = -1;
    terms.forEach(function (t) {
      var m = find(section.bodyKey, t, 0);
      if (m && (first === -1 || m.at < first)) first = m.at;
    });
    var start = Math.max(0, first - 30);
    var text = section.body.slice(start, start + 120);
    return (start > 0 ? '…' : '') + text + (start + 120 < section.body.length ? '…' : '');
  }

  // 語に当たる部分だけを <mark> で囲んで足す (文字列を HTML として解釈しない).
  function appendMarked(parent, text, terms) {
    var key = fold(text), pos = 0;
    while (pos < text.length) {
      var at = -1, len = 0;
      terms.forEach(function (t) {
        var m = find(key, t, pos);
        if (m && (at === -1 || m.at < at || (m.at === at && m.len > len))) { at = m.at; len = m.len; }
      });
      if (at === -1) break;
      parent.appendChild(document.createTextNode(text.slice(pos, at)));
      var mark = document.createElement('mark');
      mark.textContent = text.slice(at, at + len);
      parent.appendChild(mark);
      pos = at + len;
    }
    parent.appendChild(document.createTextNode(text.slice(pos)));
  }

  function el(tag, className) {
    var e = document.createElement(tag);
    if (className) e.className = className;
    return e;
  }

  function kindOf(url) {
    for (var i = 0; i < KINDS.length; i++) if (url.indexOf(KINDS[i][0]) === 0) return KINDS[i][1];
    return '';
  }

  function renderHit(hit, terms) {
    var li = el('li'), a = el('a', 'search-hit');
    var s = hit.section;
    a.href = hit.page.url + (s && s.id ? '#' + encodeURIComponent(s.id) : '');
    var title = el('span', 'search-hit-title');
    var kind = kindOf(hit.page.url);
    if (kind) {
      var badge = el('span', 'search-hit-kind');
      badge.textContent = kind;
      title.appendChild(badge);
    }
    appendMarked(title, hit.page.title, terms);
    a.appendChild(title);
    if (s && s.heading) {
      var heading = el('span', 'search-hit-heading');
      appendMarked(heading, s.heading, terms);
      a.appendChild(heading);
    }
    if (s && s.body) {
      var body = el('span', 'search-hit-body');
      appendMarked(body, snippet(s, terms), terms);
      a.appendChild(body);
    }
    li.appendChild(a);
    return li;
  }

  function init() {
    var dialog = document.getElementById('site-search');
    var openButton = document.getElementById('search-open');
    if (!dialog || !openButton || !dialog.showModal) return;
    var input = dialog.querySelector('input');
    var status = dialog.querySelector('.search-status');
    var list = dialog.querySelector('.search-results');
    var more = dialog.querySelector('.search-more');
    var pages = null, loading = null, hits = [], shown = 0, timer = 0;

    function load() {
      if (loading) return;
      status.textContent = '検索の準備をしています…';
      loading = fetch('/search-index.json')
        .then(function (r) { if (!r.ok) throw new Error('HTTP ' + r.status); return r.json(); })
        .then(function (raw) { pages = prepare(raw); run(); })
        .catch(function (e) {
          console.error('search index:', e);
          loading = null;  // 開き直すか入力したときに, もう一度読み込む
          status.textContent = '検索用のデータを読み込めませんでした. 通信の状態を確かめて, もう一度開いてください.';
        });
    }

    function showMore() {
      var terms = termsOf(input.value);
      hits.slice(shown, shown + PAGE_SIZE).forEach(function (h) { list.appendChild(renderHit(h, terms)); });
      shown = Math.min(hits.length, shown + PAGE_SIZE);
      more.hidden = shown >= hits.length;
    }

    function run() {
      clearTimeout(timer);
      if (!pages) { load(); return; }
      var query = input.value.trim();
      try { sessionStorage.setItem(STORE_KEY, query); } catch (e) {}
      list.textContent = '';
      shown = 0;
      hits = search(pages, query);
      status.textContent = !query ? '' : hits.length ? hits.length + ' ページ' : '一致するページはありません.';
      showMore();
      dialog.querySelector('.search-scroll').scrollTop = 0;
    }

    function open() {
      if (dialog.open) return;
      if (!input.value) {
        try { input.value = sessionStorage.getItem(STORE_KEY) || ''; } catch (e) {}
      }
      dialog.showModal();
      input.focus();
      input.select();
      run();
    }

    openButton.addEventListener('click', open);
    dialog.querySelector('.search-close').addEventListener('click', function () { dialog.close(); });
    dialog.addEventListener('click', function (e) {
      // 枠の外 (dialog 自身の背景) か, 結果のリンクを押したら閉じる. 同じページの節へ飛ぶときも閉じる.
      if (e.target === dialog) dialog.close();
      else if (e.target.closest('.search-hit') && !(e.metaKey || e.ctrlKey || e.shiftKey)) dialog.close();
    });
    more.addEventListener('click', showMore);
    input.addEventListener('input', function () { clearTimeout(timer); timer = setTimeout(run, 120); });
    input.addEventListener('keydown', function (e) {
      if (e.key !== 'Enter' || e.isComposing || e.keyCode === 229) return;  // かな漢字変換の確定は除く
      e.preventDefault();
      run();
      var first = list.querySelector('a');
      if (first) first.click();
    });
    document.addEventListener('keydown', function (e) {
      if (e.key !== '/' || e.metaKey || e.ctrlKey || e.altKey || e.isComposing) return;
      if (e.target.closest && e.target.closest('input, textarea, select, [contenteditable]')) return;
      e.preventDefault();
      open();
    });
  }

  if (typeof module !== 'undefined') module.exports = { prepare: prepare, search: search, snippet: snippet, termsOf: termsOf };
  else if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
