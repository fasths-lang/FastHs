"""Regenerate site/{llm,qwen}.html from the English tutorials.

    python3 -m pip install markdown-it-py==3.0.0 Pygments==2.17.2
    python3 tools/render_guides.py [--check]
"""
import argparse
from html import escape
from pathlib import Path
import re
from urllib.parse import urljoin

from markdown_it import MarkdownIt
from markdown_it.token import Token
from pygments import lex
from pygments.lexers import get_lexer_by_name
from pygments.token import Comment, Keyword, Name, Number, Operator, String

ROOT = Path(__file__).resolve().parents[1]
DOCS_URL = "https://github.com/fasths-lang/FastHs/blob/main/docs/"
GUIDES = {"LLM_FROM_SCRATCH.md": "llm", "QWEN_LORA.md": "qwen"}
LANGUAGES = {"sh": "Shell", "haskell": "FastHs", "json": "JSON", "text": "Text"}
COLORS = {
    Keyword.Type: "type", Keyword: "kw", Name.Function: "fn", Name.Variable: "fn",
    Name.Tag: "kw", String: "str", Number: "num", Operator: "op", Comment: "comment",
}


def code_block(tokens, index, options, env):
    block = tokens[index]
    lang = block.info.strip() or "text"
    lexer = get_lexer_by_name(lang, stripnl=False, ensurenl=False)
    parts = []
    for kind, text in lex(block.content.removesuffix("\n"), lexer):
        css = next((v for k, v in COLORS.items() if kind in k), None)
        value = escape(text, quote=False)
        parts.append(f'<span class="{css}">{value}</span>' if css else value)
    return (
        f'<div class="code-block"><div class="code-header"><span>{LANGUAGES[lang]}</span>'
        '<button class="copy-btn" type="button" data-copy>Copy</button></div>\n'
        f'<pre tabindex="0"><code class="language-{lang}">{"".join(parts)}</code></pre></div>\n'
    )


def render_guide(path):
    md = MarkdownIt("commonmark", {"html": False}).enable("table")
    md.renderer.rules.update(
        fence=code_block,
        table_open=lambda *_: '<div class="table-scroll" tabindex="0"><table>\n',
        table_close=lambda *_: "</table></div>\n",
    )
    source = (ROOT / "docs" / path).read_text(encoding="utf-8")
    title, _, body = source.partition("\n")
    tokens = md.parse(body)
    toc = []
    for i, token in enumerate(tokens):
        if token.type == "heading_open" and token.tag == "h2":
            step = len(toc) + 1
            token.attrSet("id", f"step-{step}")
            heading = tokens[i + 1].children
            heading[0].content = re.sub(r"^\d+\.\s+", "", heading[0].content)
            heading.insert(0, Token("html_inline", "", 0, content=f"<span>{step:02}</span>"))
            label = md.renderer.renderInline(heading, md.options, {})
            toc.append(f'<a href="#step-{step}">{label}</a>')
        for child in token.children or []:
            if child.type == "link_open":
                link = child.attrGet("href")
                if link in GUIDES:
                    child.attrSet("href", GUIDES[link] + ".html")
                elif not link.startswith("#"):
                    child.attrSet("href", urljoin(DOCS_URL, link))
    return {
        "title": escape(title.removeprefix("# ")),
        "description": escape(tokens[1].content.replace("`", "")),
        "slug": GUIDES[path],
        "toc": "\n".join(toc),
        "body": md.renderer.render(tokens, md.options, {}),
    }


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--check", action="store_true", help="fail if a guide is out of date")
    args = parser.parse_args()
    template = Path(__file__).with_name("guide.html").read_text(encoding="utf-8")
    guides = [render_guide(path) for path in GUIDES]
    for i, guide in enumerate(guides):
        other = guides[(i + 1) % len(guides)]
        guide.update(number=f"{i+1:02}", next_url=other["slug"] + ".html", next_title=other["title"])
        page = re.sub(r"{{(\w+)}}", lambda m: guide[m[1]], template)
        output = ROOT / "site" / (guide["slug"] + ".html")
        if args.check:
            if not output.exists() or output.read_text(encoding="utf-8") != page:
                raise SystemExit(f"{output} is stale. Run python3 tools/render_guides.py")
        else:
            output.parent.mkdir(exist_ok=True)
            output.write_text(page, encoding="utf-8")


if __name__ == "__main__":
    main()
