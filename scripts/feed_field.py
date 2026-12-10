#!/usr/bin/env python3
"""Convert Hakyll field blocks into an agent-feed series."""

import argparse
import base64
from collections import Counter
from dataclasses import dataclass
from html.parser import HTMLParser
import importlib.util
from itertools import zip_longest
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
from urllib.parse import quote


ROOT = Path(__file__).resolve().parents[1]
LUA_FILTER = Path(__file__).with_suffix(".lua")
SITE = "https://yakagika.github.io"
FEED_SCRIPT = Path.home() / "Developer/Swift/agent-feed/scripts/feed.py"
FORMAT = "commonmark+pipe_tables+tex_math_dollars+strikeout+raw_html"
TEMPLATE_IDS = {
    "menu-overlay", "navigation", "lecture-toc", "content", "footer",
    "back-to-top", "block-prerequisites", "bibliography", "refs",
}
SLUG = re.compile(r"[a-z0-9][a-z0-9-]*")
IMAGE = re.compile(
    r'!\[(?P<alt>(?:\\.|[^\]\\\n])*)\]\(\s*<?(?P<target>[^)\s>]+)>?'
    r'(?P<title>\s+"(?:\\.|[^"\\])*")?\s*\)'
)
HTML_TAG = re.compile(r"<(?:/?[a-zA-Z][\w:-]*(?=[\s>]|/>)[^<>]*|!--[\s\S]*?--)>")
DETAILS_OPEN = re.compile(r"<details><summary>(.*)</summary>")
FENCE_OPEN = re.compile(r"(?:[-+*] |\d+[.)] )?(`{3,}|~{3,})(.*)")
# A display or inline delimiter emitted by Pandoc always uses dollars.
INLINE_MARK = re.compile(r"\\.|(`+)|\$\$?|\n")
INLINE_MATH_END = re.compile(r"(?<!\\)\$(?![\d$])")
PROSE_ESCAPE = re.compile(r"\\\\|\\([()[\]])")
ENTITY = {"(": "&#40;", ")": "&#41;", "[": "&#91;", "]": "&#93;"}
MAX_IMAGES = 20
MAX_IMAGE_BYTES = 2 * 1024 * 1024
MAX_REQUEST_BYTES = 8 * 1024 * 1024


class ConversionError(ValueError):
    pass


def read_mapping(text, path):
    """Read the scalar and slug-list subset used in field metadata."""
    result = {}
    sequence = None
    indent = None
    for number, line in enumerate(text.splitlines(), 1):
        if not line.strip() or line.lstrip().startswith("#"):
            continue
        try:
            item = re.fullmatch(r"( +)- +([a-z0-9][a-z0-9-]*)\s*", line)
            if item and sequence:
                if indent is not None and indent != item[1]:
                    raise ConversionError("列のインデントが揃っていません")
                result[sequence].append(item[2])
                indent = item[1]
                continue
            entry = re.fullmatch(r"([a-z][a-z0-9_-]*):(?: +(.+?)\s*)?", line)
            if not entry:
                raise ConversionError("未対応の YAML 書式")
            key, value = entry[1], entry[2] or ""
            if key in result:
                raise ConversionError(f"重複した項目: {key}")
            sequence, indent = None, None
            if key in {"blocks", "requires"}:
                if not value:
                    result[key] = []
                    sequence = key
                elif value.startswith("[") and value.endswith("]"):
                    inner = value[1:-1].strip()
                    names = [name.strip() for name in inner.split(",")] if inner else []
                    if any(not SLUG.fullmatch(name) for name in names):
                        raise ConversionError(f"不正なブロック名: {value}")
                    result[key] = names
                else:
                    raise ConversionError(f"{key} はブロック名の列で指定してください")
            elif value.startswith('"'):
                result[key] = json.loads(value)
            elif re.fullmatch(r"'(?:[^']|'')*'", value):
                result[key] = value[1:-1].replace("''", "'")
            elif not value or value[0] in "[]{}>|'&*!":
                raise ConversionError("未対応の YAML の値")
            else:
                result[key] = value
        except ValueError as error:
            raise ConversionError(f"{path}:{number}: {error}") from error
    if not result.get("title"):
        raise ConversionError(f"{path}: title がありません")
    return result


@dataclass
class Block:
    field: str
    name: str
    path: Path
    meta: dict
    body: str

    @property
    def open(self):
        # BlockModel.readBlock uses .:? "open" .!= False.
        return self.meta.get("open", "false") == "true"

    @property
    def url(self):
        return f"{SITE}/fields/{self.field}/{self.name}/index.html"


def read_block(path):
    source = path.read_text(encoding="utf-8")
    match = re.fullmatch(r"---\n(.*?)\n---[ \t]*(?:\n|$)(.*)", source, re.DOTALL)
    if not match:
        raise ConversionError(f"{path}: front matter がありません")
    meta = read_mapping(match[1], path)
    if meta.get("open", "false") not in {"true", "false"}:
        raise ConversionError(f"{path}: open は true または false で指定してください")
    if "bibliography" in meta and not SLUG.fullmatch(meta["bibliography"]):
        raise ConversionError(f"{path}: 不正な bibliography")
    return Block(path.parent.name, path.stem, path, meta, match[2])


class PageIDs(HTMLParser):
    def __init__(self):
        super().__init__()
        self.ids = set()

    def handle_starttag(self, tag, attrs):
        self.ids.update(value for key, value in attrs if key == "id" and value)


def site_index(root, blocks, errors):
    index = {}
    for name, block in blocks.items():
        directory = root / "docs" / "fields" / block.field / name
        published = block.open and directory.is_dir()
        anchors = {}
        if published:
            pages = sorted(directory.glob("*.html"), key=lambda path: (path.name != "index.html", path.name))
            for page in pages:
                parser = PageIDs()
                try:
                    parser.feed(page.read_text(encoding="utf-8"))
                    parser.close()
                except (OSError, ValueError) as error:
                    errors.append(str(error))
                    continue
                for anchor in parser.ids - TEMPLATE_IDS:
                    if not anchor.startswith("ref-"):
                        encoded = quote(anchor, safe="-._~")
                        url = block.url.rsplit("/", 1)[0] + f"/{quote(page.name)}#{encoded}"
                        anchors.setdefault(anchor, url)
                        anchors.setdefault(encoded, url)
        index[name] = {
            "title": block.meta["title"], "published": published,
            "anchors": anchors, "url": block.url,
        }
    return index


def catalog(root, errors):
    fields = {}
    blocks = {}
    for path in sorted(root.glob("fields/*/field.yaml")):
        field = path.parent.name
        try:
            if not SLUG.fullmatch(field):
                raise ConversionError(f"{path}: 不正な分野名")
            meta = read_mapping(path.read_text(encoding="utf-8"), path)
            if not meta.get("blocks"):
                raise ConversionError(f"{path}: blocks がありません")
            fields[field] = meta
        except (OSError, ValueError) as error:
            errors.append(str(error))
            continue
        for name in meta["blocks"]:
            try:
                if name in blocks:
                    raise ConversionError(f"{path}: 重複したブロック名: {name}")
                blocks[name] = read_block(path.with_name(f"{name}.md"))
            except (OSError, ValueError) as error:
                errors.append(str(error))
    return fields, blocks


def pandoc_command():
    return shutil.which("pandoc") or "/opt/homebrew/bin/pandoc"


def convert(root, block, index, temporary):
    settings = temporary / "context.json"
    report = temporary / "report.json"
    report.unlink(missing_ok=True)
    bibliography = block.meta.get("bibliography")
    settings.write_text(json.dumps({
        "block": block.name, "site": SITE, "blocks": index,
        "requires": block.meta.get("requires", []), "citeproc": bool(bibliography),
    }, ensure_ascii=False), encoding="utf-8")
    command = [
        pandoc_command(), "-f", "markdown", "-t", FORMAT, "--wrap=none",
    ]
    if bibliography:
        command += [
            "--citeproc", "--bibliography", str(root / "bib" / f"{bibliography}.bib"),
            "--csl", str(root / "bib" / "apa.csl"), "-M", "link-citations=false",
            "-M", "reference-section-title=参考文献",
        ]
    command += ["--lua-filter", str(LUA_FILTER)]
    run = subprocess.run(
        command, input=block.body, capture_output=True, text=True, encoding="utf-8", cwd=root,
        env={**os.environ, "FEED_FIELD_CONTEXT": str(settings), "FEED_FIELD_REPORT": str(report)},
    )
    diagnostics = run.stderr.strip()
    if run.returncode:
        raise ConversionError(f"Pandoc exit {run.returncode}\n{diagnostics}")
    metadata = json.loads(report.read_text(encoding="utf-8"))
    for key in ("errors", "warnings", "headings", "tables", "images"):
        # Pandoc serializes an empty Lua table as an object.
        metadata[key] = metadata.get(key) or []
    if diagnostics:
        target = "errors" if bibliography else "warnings"
        metadata[target].append(diagnostics)
    return run.stdout, metadata


def line_content(line):
    """Remove quote prefixes and indentation before a block marker."""
    return re.sub(r"^[ \t]*(?:>[ \t]*)*", "", line)


def closing_backticks(text, start, width):
    for run in re.finditer(r"`+", text[start:]):
        if len(run[0]) == width:
            return start + run.end()
    return None


def markdown_parts(body):
    """Yield (kind, text) spans, preserving the writer's line structure."""
    offset = plain = 0
    length = len(body)
    while offset < length:
        end = None
        kind = None
        if offset == 0 or body[offset - 1] == "\n":
            newline = body.find("\n", offset)
            line = body[offset:newline if newline >= 0 else length]
            fence = FENCE_OPEN.fullmatch(line_content(line))
            if fence and (fence[1].startswith("~") or "`" not in fence[2]):
                marker = fence[1]
                closing = re.compile(re.escape(marker[0]) + r"{" + str(len(marker)) + r",}\s*")
                end = offset + len(line) + 1
                while end < length:
                    next_end = body.find("\n", end)
                    next_end = length if next_end == -1 else next_end + 1
                    closed = closing.fullmatch(line_content(body[end:next_end]))
                    end = next_end
                    if closed:
                        break
                end = min(length, end)
                kind = "code"
        if end is None:
            mark = INLINE_MARK.search(body, offset)
            if not mark:
                break
            token = mark[0]
            offset = mark.start()
            if token.startswith("`"):
                end = closing_backticks(body, mark.end(), len(token))
                kind = "code"
            elif token == "$$":
                close = body.find("$$", mark.end())
                prefix_start = body.rfind("\n", 0, offset) + 1
                prefix = line_content(body[prefix_start:offset])
                block_start = not prefix or re.fullmatch(r"[-+*] |\d+[.)] ", prefix)
                end = close + 2 if close >= 0 else mark.end()
                suffix = body[end:].partition("\n")[0]
                kind = "display" if block_start and close >= 0 and not suffix.strip() else "broken_display"
            elif token == "$" and mark.end() < length and not body[mark.end()].isspace():
                # The app never treats a code span or a blank line as inline TeX.
                paragraph = re.split(r"\n[ \t]*\n", body[mark.end():], maxsplit=1)[0]
                paragraph = paragraph.split("`", 1)[0]
                close = INLINE_MATH_END.search(paragraph)
                if close and close.start() > 0 and not paragraph[close.start() - 1].isspace():
                    end = mark.end() + close.end()
                    kind = "math"
            if end is None:
                offset = mark.end()
                continue
        if plain < offset:
            yield "text", body[plain:offset]
        yield kind, body[offset:end]
        offset = plain = end
    if plain < length:
        yield "text", body[plain:]


def normalize_parens(body):
    parts = []
    for kind, content in markdown_parts(body):
        if kind == "text":
            content = PROSE_ESCAPE.sub(lambda match: ENTITY[match[1]] if match[1] else match[0], content)
        parts.append(content)
    return "".join(parts)


def outside_code_and_math(body):
    """Blank protected text while retaining original positions and newlines."""
    return "".join(
        content if kind == "text" else re.sub(r"[^\n]", " ", content)
        for kind, content in markdown_parts(body)
    )


def collect_images(feed, root, body, expected):
    """Supply simple image labels to the feed helper and restore the original labels."""
    root = root.resolve()
    view = outside_code_and_math(body)
    matches = [match for match in IMAGE.finditer(body) if view[match.start():match.start() + 2] == "!["]
    actual = Counter(match["target"] for match in matches)
    expected = Counter(expected)
    errors = []
    for name in sorted(set(expected) | set(actual)):
        if actual[name] != expected[name]:
            errors.append(f"画像の参照数が一致しません: {name}")
        path = (root / name).resolve()
        if not path.is_relative_to(root / "images") or not path.is_file():
            errors.append(f"画像ファイルがありません: {name}")
        elif path.stat().st_size > MAX_IMAGE_BYTES:
            errors.append(f"画像が 2 MB を超えています: {name}")
    if errors:
        return body, [], errors

    # collect_images does not recognize escaped brackets in the alt text and drops titles.
    # Pass only the real image references, with simple labels, then restore both from Pandoc.
    references = "\n".join(f"![{i}]({match['target']})" for i, match in enumerate(matches))
    converted, attachments = feed.collect_images(references, root)
    destinations = [match["target"] for match in IMAGE.finditer(converted)]
    paths = {root.joinpath(name).resolve() for name in actual}
    if (len(destinations) != len(matches) or len(attachments) != len(paths)
            or any(not target.startswith("attachment:") for target in destinations)):
        return body, attachments, ["画像をすべて添付に変換できませんでした"]
    pieces = []
    offset = 0
    for match, target in zip(matches, destinations):
        pieces.append(body[offset:match.start()])
        pieces.append(f"![{match['alt']}]({target}{match['title'] or ''})")
        offset = match.end()
    pieces.append(body[offset:])
    return "".join(pieces), attachments, []


def markup_errors(body):
    text = outside_code_and_math(body)
    problems = []
    for pattern, description in [
        (r"(?m)^\s*(?:>\s*)*:::", "::: が残っています"),
        (r"\b(?:block|material):", "block: または material: が残っています"),
        (r"{[#.]", "属性が残っています"),
        (r"\[\^", "脚注の記法が残っています"),
        (r"\\[([]", "数式と衝突するエスケープが残っています"),
    ]:
        if re.search(pattern, text):
            problems.append(description)
    depth = 0
    for line in text.splitlines():
        content = line_content(line)
        opened = DETAILS_OPEN.fullmatch(content)
        if opened:
            depth += 1
            content = opened[1]
        elif content == "</details>":
            depth -= 1
            if depth < 0:
                problems.append("対応する <details> がありません")
                depth = 0
            continue
        if HTML_TAG.search(content):
            problems.append(f"未対応の HTML: {HTML_TAG.search(content)[0]}")
    if depth:
        problems.append("対応する </details> がありません")
    if any(kind == "broken_display" for kind, _ in markdown_parts(body)):
        problems.append("行頭にないか閉じていない display math があります")
    return problems


def attachment_errors(body, attachments):
    text = outside_code_and_math(body)
    refs = set()
    problems = []
    for match in IMAGE.finditer(body):
        if text[match.start():match.start() + 2] != "![":
            continue
        target = match["target"]
        if target.startswith("attachment:"):
            refs.add(target.removeprefix("attachment:"))
        else:
            problems.append(f"添付への変換が残っています: {target}")
    names = [item["name"] for item in attachments]
    if set(names) != refs or len(names) != len(refs):
        problems.append("本文の画像参照と添付が一致しません")
    if len(attachments) > MAX_IMAGES:
        problems.append(f"添付が {MAX_IMAGES} 枚を超えています")
    for item in attachments:
        if not re.fullmatch(r"[A-Za-z0-9._-]{1,100}", item["name"]):
            problems.append(f"不正な添付名: {item['name']}")
        if attachment_size(item) > MAX_IMAGE_BYTES:
            problems.append(f"添付が 2 MB を超えています: {item['name']}")
    return problems


def attachment_size(item):
    return len(base64.b64decode(item["data_base64"], validate=True))


def load_feed(path):
    spec = importlib.util.spec_from_file_location("agent_feed_cli", path)
    if spec is None or spec.loader is None:
        raise ConversionError(f"agent-feed の CLI を読み込めません: {path}")
    module = importlib.util.module_from_spec(spec)
    previous = sys.dont_write_bytecode
    try:
        sys.dont_write_bytecode = True
        spec.loader.exec_module(module)
    finally:
        sys.dont_write_bytecode = previous
    return module


# Load the actual renderer, as AgentFeed's JavaScriptCore tests do. Observe table
# rows before markdown-it pads or truncates their cells to the header width.
RENDER_JS = r"""
const fs = require('node:fs');
const path = require('node:path');
const vm = require('node:vm');
const directory = process.argv[1];
const read = name => fs.readFileSync(path.join(directory, name), 'utf8');
const escape = value => String(value).replace(/[&<>"]/g, char =>
  ({'&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;'})[char]);
const document = {
  createElement(tag) {
    return {
      textContent: '', className: '',
      setAttribute() {},
      get outerHTML() {
        return '<' + tag + ' class="' + escape(this.className) + '">' +
          escape(this.textContent) + '</' + tag + '>';
      }
    };
  }
};
const scope = vm.createContext({window: {}, document});
for (const file of ['markdown-it.min.js', 'katex.min.js', 'highlight.min.js']) {
  vm.runInContext(read(file), scope, {filename: file});
}
let tableWidths = [], malformedRows = 0, mathErrors = 0;
const renderMath = scope.katex.renderToString;
scope.katex.renderToString = (...args) => {
  try {
    // With throwOnError disabled, unsupported commands can render in red without
    // a katex-error class. Check the same input with errors enabled as well.
    renderMath(args[0], {...args[1], throwOnError: true});
  } catch (error) {
    mathErrors++;
  }
  return renderMath(...args);
};
function width(line) {
  // The table rule ignores optional leading/trailing separators and escaped pipes.
  const row = line.trim().replace(/^\|/, '').replace(/(?<!\\)\|$/, '');
  return row.split(/(?<!\\)\|/).length;
}
const markdownit = scope.markdownit;
scope.markdownit = options => {
  const md = markdownit(options);
  const ruler = md.block.ruler;
  const rule = ruler.__rules__.find(rule => rule.name === 'table');
  const parseTable = rule.fn;
  ruler.at('table', (state, start, end, silent) => {
    const accepted = parseTable(state, start, end, silent);
    if (accepted && !silent) {
      const line = n => state.src.slice(state.bMarks[n] + state.tShift[n], state.eMarks[n]);
      const columns = width(line(start));
      tableWidths.push(columns);
      for (let n = start + 2; n < state.line; n++) {
        if (width(line(n)) !== columns) malformedRows++;
      }
    }
    return accepted;
  }, {alt: rule.alt});
  return md;
};
vm.runInContext(read('post-render.js'), scope, {filename: 'post-render.js'});
const bodies = JSON.parse(fs.readFileSync(0, 'utf8'));
const reports = bodies.map(body => {
  tableWidths = [];
  malformedRows = mathErrors = 0;
  const html = scope.window.renderMarkdown(body);
  return {html, tableWidths, malformedRows, mathErrors};
});
process.stdout.write(JSON.stringify(reports));
"""


class RenderedText(HTMLParser):
    """Count literal HTML tags in rendered prose, excluding code and KaTeX."""

    VOID = {"area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "param", "source", "track", "wbr"}

    def __init__(self):
        super().__init__()
        self.stack = []
        self.tags = 0

    def handle_starttag(self, tag, attrs):
        if tag not in self.VOID:
            classes = (dict(attrs).get("class") or "").split()
            self.stack.append((tag, tag in {"code", "pre"} or "katex" in classes or "katex-error" in classes))

    def handle_startendtag(self, tag, attrs):
        pass

    def handle_endtag(self, tag):
        for i in reversed(range(len(self.stack))):
            if self.stack[i][0] == tag:
                del self.stack[i:]
                break

    def handle_data(self, data):
        if not any(protected for _, protected in self.stack):
            self.tags += len(HTML_TAG.findall(data))


def render_check(directory, bodies, tables, node):
    run = subprocess.run(
        [node, "-e", RENDER_JS, str(directory)], input=json.dumps(bodies, ensure_ascii=False),
        capture_output=True, text=True, encoding="utf-8",
    )
    if run.returncode:
        raise ConversionError(f"描画検査 exit {run.returncode}\n{run.stderr.strip()}")
    results = []
    for report, expected in zip(json.loads(run.stdout), tables, strict=True):
        parser = RenderedText()
        parser.feed(report["html"])
        parser.close()
        wrong_columns = sum(actual != planned for actual, planned in zip_longest(report["tableWidths"], expected))
        results.append({
            "katex_errors": report["mathErrors"],
            "table_column_errors": report["malformedRows"] + wrong_columns,
            "literal_html_tags": parser.tags,
        })
    return results


@dataclass
class Post:
    block: Block
    payload: dict
    tables: list
    warnings: list
    rendering: dict | None = None

    @property
    def series(self):
        return self.payload["metadata"]["series"]

    @property
    def filename(self):
        return f"{self.series['index']:02d}-{self.block.name}.md"

    def manifest(self):
        item = {key: self.payload[key] for key in ("title", "external_id", "summary", "tags", "links")}
        item.update(
            series=self.series, warnings=self.warnings,
            attachments=[
                {"name": entry["name"], "bytes": attachment_size(entry)}
                for entry in self.payload["attachments"]
            ],
        )
        if self.rendering is not None:
            item["render_check"] = self.rendering
        return item


def truncated_summary(headings):
    text = "節: " + ", ".join(headings) if headings else ""
    return text if len(text) <= 120 else text[:119] + "…"


def request_size(post, request_id):
    # Client._post uses the defaults of json.dumps for the request envelope.
    message = {
        "jsonrpc": "2.0", "id": request_id, "method": "tools/call",
        "params": {"name": "upsert_posts", "arguments": {"posts": [post]}},
    }
    return len(json.dumps(message).encode())


def prepare_post(root, block, field, index, ordinal, temporary, feed, args):
    body, metadata = convert(root, block, index, temporary)
    body = normalize_parens(body)
    body, attachments, image_errors = collect_images(feed, root, body, metadata["images"])
    problems = metadata["errors"] + image_errors + markup_errors(body) + attachment_errors(body, attachments)
    payload = {
        "source": args.source, "external_id": f"fields/{block.field}/{block.name}.md",
        "category": args.category, "kind": "note", "title": block.meta["title"],
        "body_md": body, "summary": truncated_summary(metadata["headings"]),
        "tags": [field["title"]], "links": [block.url] if index[block.name]["published"] else [],
        "attachments": attachments,
        "metadata": {"series": {
            "id": f"fields/{block.field}", "index": ordinal,
            "total": len(field["blocks"]), "title": field["title"],
        }},
    }
    return Post(block, payload, metadata["tables"], list(dict.fromkeys(metadata["warnings"]))), problems


def write_preview(directory, posts):
    directory.mkdir(parents=True, exist_ok=True)
    for post in posts:
        (directory / post.filename).write_text(
            f"# {post.payload['title']}\n\n{post.payload['body_md']}", encoding="utf-8",
        )
    (directory / "manifest.json").write_text(
        json.dumps([post.manifest() for post in posts], ensure_ascii=False, indent=2) + "\n",
        encoding="utf-8",
    )


def parser():
    cli = argparse.ArgumentParser(description=__doc__)
    cli.add_argument("field", metavar="分野")
    cli.add_argument("--only", metavar="BLOCK", action="extend", nargs="+")
    cli.add_argument("--include-closed", action="store_true")
    cli.add_argument("--out-dir", type=Path)
    cli.add_argument("--send", action="store_true")
    cli.add_argument("--category")
    cli.add_argument("--agent", default="haskell-blog")
    cli.add_argument("--source", default="blog")
    cli.add_argument("--render-check", action="store_true")
    return cli


def check_post_rendering(posts, directory, warnings, errors):
    node = shutil.which("node")
    if node is None:
        warnings.append("描画検査を飛ばした: node がありません")
        return
    if not (directory / "post-render.js").is_file():
        warnings.append(f"描画検査を飛ばした: agent-feed の描画リソースがありません ({directory})")
        return
    try:
        results = render_check(directory, [post.payload["body_md"] for post in posts],
                               [post.tables for post in posts], node)
    except (OSError, ValueError) as error:
        errors.append(str(error))
        return
    for post, rendering in zip(posts, results, strict=True):
        post.rendering = rendering
        if any(rendering.values()):
            errors.append(f"{post.block.name}: 描画検査でエラーがありました")


def send_posts(feed, posts, agent, errors):
    if not posts:
        return
    try:
        client = feed.Client(os.environ.get("AGENT_FEED_URL", feed.DEFAULT_URL), feed.read_token(agent))
    except (OSError, ValueError, feed.FeedError) as error:
        errors.append(str(error))
        return
    for post in posts:
        try:
            print(client.call("upsert_posts", {"posts": [post.payload]}))
        except (OSError, ValueError, feed.FeedError) as error:
            errors.append(f"{post.block.name}: {error}")


def main(argv=None, *, root=ROOT):
    cli = parser()
    args = cli.parse_args(argv)
    if args.send and not args.category:
        cli.error("--send には --category が必要です")
    errors, warnings, posts = [], [], []
    fields, blocks = catalog(root, errors)
    field = fields.get(args.field)
    if field is None:
        errors.append(f"不明な分野: {args.field}")
    else:
        only = set(args.only or [])
        for name in sorted(only - set(field["blocks"])):
            errors.append(f"{args.field} にないブロック: {name}")
        feed_path = Path(os.environ.get("AGENT_FEED_SCRIPT", str(FEED_SCRIPT))).expanduser().resolve()
        try:
            feed = load_feed(feed_path)
        except (OSError, ValueError, ImportError) as error:
            errors.append(str(error))
            feed = None
        if feed is not None:
            index = site_index(root, blocks, errors)
            with tempfile.TemporaryDirectory(prefix="feed-field-") as staging:
                temporary = Path(staging)
                for ordinal, name in enumerate(field["blocks"], 1):
                    if (only and name not in only) or name not in blocks:
                        continue
                    block = blocks[name]
                    if not block.open and not args.include_closed:
                        print(f"{ordinal:02d} {name} 飛ばした (未公開)")
                        continue
                    try:
                        post, problems = prepare_post(root, block, field, index, ordinal, temporary, feed, args)
                        if request_size(post.payload, len(posts) + 2) > MAX_REQUEST_BYTES:
                            problems.append("リクエストの JSON が 8 MB を超えています")
                        warnings.extend(f"{name}: {message}" for message in post.warnings)
                        errors.extend(f"{name}: {message}" for message in problems)
                        posts.append(post)
                    except (OSError, ValueError) as error:
                        errors.append(f"{name}: {error}")
            if args.render_check or args.send:
                directory = feed_path.parent.parent / "AgentFeed" / "Resources" / "PostRenderer"
                check_post_rendering(posts, directory, warnings, errors)

            for post in posts:
                details = ""
                if post.rendering is not None:
                    metrics = post.rendering
                    details = (
                        f" | KaTeX error {metrics['katex_errors']}, 表の列エラー {metrics['table_column_errors']},"
                        f" 文字のままの HTML {metrics['literal_html_tags']}"
                    )
                count = len(post.payload["attachments"])
                print(f"{post.filename} {post.payload['title']} | 添付 {count} | warning {len(post.warnings)}{details}")

            if not errors:
                if args.send:
                    send_posts(feed, posts, args.agent, errors)
                else:
                    try:
                        write_preview(args.out_dir or root / "_scratch" / "feed" / args.field, posts)
                    except (OSError, ValueError) as error:
                        errors.append(str(error))

    for message in warnings:
        print(f"warning: {message}", file=sys.stderr)
    for message in errors:
        print(f"error: {message}", file=sys.stderr)
    return int(bool(errors))


if __name__ == "__main__":
    sys.exit(main())
