"""docs/search-index.json (サイト内検索の索引) を, 公開する HTML と突き合わせる.

使い方: python3 scripts/test_search_index.py  (stack exec main rebuild の後)
"""
import html
import json
import re
import shutil
import subprocess
import unittest
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs"
SITE = "https://yakagika.github.io"
LISTINGS = {"/", "/research.html", "/posts.html", "/lectures.html"}


def page_html(url):
    return (DOCS / (url.lstrip("/") + ("index.html" if url.endswith("/") else ""))).read_text()


def squeeze(text):
    return re.sub(r"\s+", "", text)


class SearchIndexTest(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.pages = json.loads((DOCS / "search-index.json").read_text())
        cls.html = {url: page_html(url) for url, _, _ in cls.pages}

    def test_covers_sitemap(self):
        locs = re.findall(r"<loc>(.*?)</loc>", (DOCS / "sitemap.xml").read_text())
        expected = set()
        for loc in locs:
            url = html.unescape(loc).removeprefix(SITE)
            canonical = re.search(r'<link rel="canonical" href="([^"]*)"', page_html(url))
            if url not in LISTINGS and (canonical is None or canonical[1].removesuffix("index.html") == SITE + url):
                expected.add(url)
        urls = [url for url, _, _ in self.pages]
        self.assertEqual(len(urls), len(set(urls)))
        self.assertEqual(set(urls), expected)

    def test_titles_and_anchors(self):
        for url, title, sections in self.pages:
            with self.subTest(url=url):
                self.assertTrue(title)
                self.assertTrue(any(body for _, _, body in sections))
                ids = {html.unescape(i) for i in re.findall(r'\bid="([^"]*)"', self.html[url])}
                self.assertEqual([a for a, _, _ in sections if a and a not in ids], [])

    def test_protected_answers_are_absent(self):
        checked = 0
        for url, _, sections in self.pages:
            index_text = squeeze("".join(h + b for _, h, b in sections))
            for answer in re.findall(r"<details[^>]*\bprotected\b.*?</details>", self.html[url], re.S):
                page_rest = squeeze(html.unescape(re.sub(r"<[^>]+>", "", self.html[url].replace(answer, ""))))
                for code in re.findall(r"<code[^>]*>(.*?)</code>", answer, re.S):
                    text = squeeze(html.unescape(re.sub(r"<[^>]+>", "", code)))
                    # 問題文など, 回答例の外にも同じ文字列があるものは漏れではない.
                    if len(text) >= 40 and text not in page_rest:
                        checked += 1
                        self.assertNotIn(text, index_text, url)
        self.assertGreater(checked, 0)

    @unittest.skipUnless(shutil.which("node"), "node が無い")
    def test_search_finds_every_page_containing_the_word(self):
        """js/search.js の結果が, 索引に語を含むページの全部と一致する."""
        words = ["因果推論", "回帰分析", "機械学習", "モナド", "Python", "ｐｙｔｈｏｎ", "回帰 分析", "t検定", "C++", "存在しない語句"]
        script = """
          const s = require('./js/search.js'), fs = require('fs');
          const pages = s.prepare(JSON.parse(fs.readFileSync('docs/search-index.json')));
          console.log(JSON.stringify(JSON.parse(process.argv[1]).map(w => s.search(pages, w).map(h => h.page.url))));
        """
        out = subprocess.run(["node", "-e", script, json.dumps(words)], cwd=ROOT, check=True,
                             capture_output=True, text=True).stdout
        for word, found in zip(words, json.loads(out)):
            terms = word.replace("ｐｙｔｈｏｎ", "python").lower().split()
            # 英数字と和文の境では, 本文の空白の有無を問わない.
            terms = [re.escape(t).replace("t検定", "t ?検定") for t in terms]
            expected = {url for url, title, sections in self.pages
                        if all(any(re.search(t, part.lower()) for part in [title, *(x for s in sections for x in s[1:])])
                               for t in terms)}
            with self.subTest(word=word):
                self.assertEqual(set(found), expected)


if __name__ == "__main__":
    unittest.main()
