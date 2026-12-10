"""Local conversion tests. Only the renderer test needs an agent-feed checkout."""

import base64
from contextlib import redirect_stderr, redirect_stdout
from io import StringIO
import json
import os
from pathlib import Path
import re
import shutil
import tempfile
from types import SimpleNamespace
import unittest
from unittest.mock import patch

from scripts import feed_field as field


def fixture_collector(body, root):
    """Implement the feed helper's contract for the simple fixture image names."""
    attachments = {}

    def replace(match):
        label, filename = match.groups()
        path = root / filename
        if path.is_file() and path.suffix == ".png":
            attachments[path] = {
                "name": path.name, "mime_type": "image/png",
                "data_base64": base64.b64encode(path.read_bytes()).decode(),
            }
            return f"![{label}](attachment:{path.name})"
        return match[0]

    converted = re.sub(r"!\[(\d+)\]\(([^()]+)\)", replace, body)
    return converted, list(attachments.values())


class FieldConversionTests(unittest.TestCase):
    def setUp(self):
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.write("fields/sample/field.yaml", 'title: "分野"\nblocks: [main, next, draft, implicit]')
        self.write("fields/sample/next.md", "---\ntitle: 次の題\nopen: true\n---\n# 次の節")
        self.write("fields/sample/draft.md", "---\ntitle: 準備中の題\nopen: false\n---\n# 準備中")
        self.write("fields/sample/implicit.md", "---\ntitle: 既定の題\n---\n# 準備中")
        self.write("docs/fields/sample/next/index.html", '<h1 id="first">先頭</h1>')
        self.write("docs/fields/sample/next/first.html", "<p>先頭の見出しは入口にある</p>")
        self.write("docs/fields/sample/next/later.html", '<div id="later">次の節</div>')
        self.write("docs/fields/sample/main/index.html", '<h1 id="main">見出し</h1>')
        self.write("docs/fields/sample/main/sub.html", '<h1 id="sub">下の節</h1>')
        self.write("docs/fields/sample/draft/index.html", '<span id="d">準備中</span>')
        self.write("docs/fields/sample/implicit/index.html", '<span id="i">準備中</span>')
        self.write_main("# 見出し {#main}\n\n本文です.")
        self.feed = SimpleNamespace(collect_images=fixture_collector)

    def write(self, relpath, text):
        path = self.root / relpath
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

    def write_main(self, body, metadata=""):
        self.write("fields/sample/main.md", f"---\ntitle: 試験の題\nopen: true\n{metadata}---\n\n{body}\n")

    def convert(self):
        problems = []
        fields, blocks = field.catalog(self.root, problems)
        index = field.site_index(self.root, blocks, problems)
        self.assertEqual(problems, [])
        args = field.parser().parse_args(["sample"])
        post, problems = field.prepare_post(
            self.root, blocks["main"], fields["sample"], index, 1, self.root, self.feed, args,
        )
        return post, problems

    def run_cli(self, *args):
        output, diagnostics = StringIO(), StringIO()
        with patch.object(field, "load_feed", return_value=self.feed):
            with redirect_stdout(output), redirect_stderr(diagnostics):
                exit_code = field.main(["sample", *args], root=self.root)
        return exit_code, output.getvalue(), diagnostics.getvalue()

    def test_callouts_details_footnote_and_summary(self):
        self.write_main("""# 本節 {#main}

::: {.note #note-id}
## 用語

補足の本文.
:::

::: warn
注意の本文.
:::

本文に注があります.[^n]

[^n]: 注の中身.

# 演習

<details class="protected" data-pass="test">
<summary>回答 **そのまま**</summary>

答えです.

</details>
""")
        post, problems = self.convert()
        self.assertEqual(problems, [])
        self.assertEqual(post.payload["summary"], "節: 本節")
        body = post.payload["body_md"]
        self.assertIn("> **補足: 用語**\n>\n> 補足の本文.", body)
        self.assertIn("> **注意**\n>\n> 注意の本文.", body)
        self.assertIn("<details><summary>回答 **そのまま**</summary>\n\n答えです.\n\n</details>", body)
        self.assertIn("&#91;注 1&#93;", body)
        self.assertRegex(body, r"# 注\n\n1\. +注の中身\.")

    def test_callout_with_bold_title_keeps_one_label(self):
        self.write_main("""# 本節 {#main}

::: note
**補足. 用語の由来**

補足の本文.
:::

::: warn
**注意. 読み違い**

注意の本文.
:::

::: note
**強調** で始まる本文.
:::
""")
        post, problems = self.convert()
        self.assertEqual(problems, [])
        body = post.payload["body_md"]
        self.assertIn("> **補足. 用語の由来**\n>\n> 補足の本文.", body)
        self.assertIn("> **注意. 読み違い**\n>\n> 注意の本文.", body)
        self.assertNotIn("> **補足**\n>\n> **補足.", body)
        self.assertNotIn("> **注意**\n>\n> **注意.", body)
        self.assertIn("> **補足**\n>\n> **強調** で始まる本文.", body)

    def test_citation_and_note_order(self):
        self.write(
            "bib/sample.bib",
            "@book{test, title={和文の題}, author={Example, Alice}, year={2024}}\n",
        )
        shutil.copyfile(field.ROOT / "bib/apa.csl", self.root / "bib/apa.csl")
        self.write_main("# 本節\n\n文 [@test].[^n]\n\n[^n]: 脚注です.", "bibliography: sample\n")
        post, problems = self.convert()
        self.assertEqual(problems, [])
        body = post.payload["body_md"]
        self.assertIn("(Example, 2024)", body)
        self.assertLess(body.index("# 注"), body.index("# 参考文献"))
        self.assertIn("『和文の題』", body)
        self.write_main("文 [@missing].", "bibliography: sample\n")
        _, problems = self.convert()
        self.assertTrue(any("missing" in problem for problem in problems), problems)

    def test_links_and_prerequisites(self):
        self.write_main(
            "[先頭](block:next#first), [後の節](block:next#later), [自分](#sub), "
            "[不存在](block:next#missing), [未公開](block:draft#d), "
            "[既定値](block:implicit#i), [外部](https://example.test/), [資料](/handout.html#id).",
            "requires: [next, draft]\n",
        )
        post, problems = self.convert()
        self.assertEqual(problems, [])
        body = post.payload["body_md"]
        site = field.SITE + "/fields/sample"
        self.assertTrue(body.startswith(f"前提のブロック: [次の題]({site}/next/index.html), 準備中の題"))
        for label, destination in {
            "先頭": f"{site}/next/index.html#first",
            "後の節": f"{site}/next/later.html#later",
            "自分": f"{site}/main/sub.html#sub",
            "不存在": f"{site}/next/index.html",
            "外部": "https://example.test/",
            "資料": f"{field.SITE}/handout.html#id",
        }.items():
            with self.subTest(label=label):
                self.assertIn(f"[{label}]({destination})", body)
        self.assertIn("未公開, 既定値", body)
        self.assertEqual(len(post.warnings), 4)
        self.assertTrue(any("next#missing" in warning for warning in post.warnings))
        self.assertTrue(any("draft#d" in warning for warning in post.warnings))
        self.assertTrue(any("implicit#i" in warning for warning in post.warnings))
        self.assertEqual(
            field.read_mapping("title: X\nrequires:\n  - next\n  - draft", "fixture")["requires"],
            ["next", "draft"],
        )
        for invalid in ("next", "[next, {draft: true}]", "|\n  next"):
            with self.subTest(invalid=invalid), self.assertRaises(field.ConversionError):
                field.read_mapping(f"title: X\nrequires: {invalid}", "fixture")
        shutil.rmtree(self.root / "docs/fields/sample/next")
        post, problems = self.convert()
        self.assertEqual(problems, [])
        self.assertTrue(post.payload["body_md"].startswith("前提のブロック: 次の題, 準備中の題"))
        self.assertTrue(any("未公開のブロック: next#later" in warning for warning in post.warnings))

    def test_figure_and_repeated_inline_image(self):
        image = self.root / "images/chart.png"
        image.parent.mkdir()
        image.write_bytes(b"fixture bytes")
        self.write_main(
            '![図の説明](/images/chart.png "画像の題"){.wide}\n\n'
            '前 ![同じ図](/images/chart.png) 後.\n\n'
            '```markdown\n![サンプル](images/example.png)\n```',
        )
        post, problems = self.convert()
        self.assertEqual(problems, [])
        body = post.payload["body_md"]
        self.assertIn('![図の説明](attachment:chart.png "画像の題")\n\n図: 図の説明', body)
        self.assertIn("前 ![同じ図](attachment:chart.png) 後.", body)
        self.assertIn("![サンプル](images/example.png)", body)
        self.assertEqual(post.manifest()["attachments"], [{"name": "chart.png", "bytes": 13}])
        image.unlink()
        _, problems = self.convert()
        self.assertTrue(any("画像ファイルがありません" in problem for problem in problems), problems)

    def test_table_code_parentheses_and_display_math(self):
        self.write_main(r"""| A | B |
|---|---|
| <code>P&gt;&#124;t&#124;</code> | (a) |

前 $a\left(x\right)$ $$x\\[2pt]
+ y$$ 後.

`\(そのまま\)`

```
\[そのまま\]
```
""")
        post, problems = self.convert()
        self.assertEqual(problems, [])
        body = post.payload["body_md"]
        self.assertIn(r"`P>\|t\|`", body)
        self.assertIn("&#40;a&#41;", body)
        self.assertIn("前 $a\\left(x\\right)$\n\n$$x\\\\[2pt]\n+ y$$\n\n後.", body)
        self.assertIn(r"`\(そのまま\)`", body)
        self.assertIn(r"\[そのまま\]", body)

    def test_cli_defaults_and_include_closed(self):
        exit_code, stdout, stderr = self.run_cli()
        self.assertEqual((exit_code, stderr), (0, ""))
        self.assertIn("03 draft 飛ばした", stdout)
        self.assertIn("04 implicit 飛ばした", stdout)
        out_dir = self.root / "_scratch/feed/sample"
        manifest = json.loads((out_dir / "manifest.json").read_text())
        self.assertEqual([post["series"]["index"] for post in manifest], [1, 2])
        self.assertEqual(manifest[0]["external_id"], "fields/sample/main.md")
        self.assertTrue((out_dir / "01-main.md").read_text().startswith("# 試験の題\n\n"))

        exit_code, _, stderr = self.run_cli("--only", "draft", "implicit", "--include-closed")
        self.assertEqual((exit_code, stderr), (0, ""))
        manifest = json.loads((out_dir / "manifest.json").read_text())
        self.assertEqual([post["links"] for post in manifest], [[], []])
        self.assertEqual([(post["series"]["index"], post["series"]["total"]) for post in manifest],
                         [(3, 4), (4, 4)])

    def test_validation_and_aggregated_errors(self):
        bad = r""":::
block:x material:x
{#id} {.wide}
<details><summary>回答</summary>
<span>タグ</span>
[^footnote]
\(a\)
文の途中 $$x$$
"""
        self.assertEqual(len(field.markup_errors(bad)), 8)
        self.assertTrue(field.attachment_errors("![図](images/f.png)", []))
        self.assertEqual(field.markup_errors("```\nblock:x <div>\n```\n\n<https://example.test/>"), [])
        self.write_main("[未知のリンク](unknown:x).\n\n<script>未対応 HTML</script>")
        self.write("fields/sample/next.md", "---\ntitle: 次\nopen: true\n---\n![図](/images/missing.png)")
        exit_code, _, diagnostics = self.run_cli()
        self.assertEqual(exit_code, 1)
        self.assertIn("main: 未対応のリンク", diagnostics)
        self.assertIn("main: 未対応の Raw", diagnostics)
        self.assertIn("next: 画像ファイルがありません", diagnostics)


class RendererTests(unittest.TestCase):
    def test_application_rules_and_diagnostics(self):
        node = shutil.which("node")
        feed_path = Path(os.environ.get("AGENT_FEED_SCRIPT", str(field.FEED_SCRIPT))).expanduser().resolve()
        directory = feed_path.parent.parent / "AgentFeed/Resources/PostRenderer"
        if not node or not (directory / "post-render.js").is_file():
            self.skipTest("node または agent-feed の描画リソースがありません")
        good = r"""<details><summary>回答</summary>

| A | B |
|---|---|
| `P>\|t\|` | $x^2$ |

$$
x
+ y
$$

```html
<span>ここはコード</span>
```

</details>
"""
        bad = r"""<details><summary>回答</summary>

| A | B |
|---|---|
| a | b | c |

$\badKaTeXCommand$
<span>タグ</span>

</details>
"""
        good_result, bad_result = field.render_check(directory, [good, bad], [[2], [2]], node)
        self.assertEqual(good_result, {"katex_errors": 0, "table_column_errors": 0, "literal_html_tags": 0})
        self.assertEqual(bad_result, {"katex_errors": 1, "table_column_errors": 1, "literal_html_tags": 2})


if __name__ == "__main__":
    unittest.main()
