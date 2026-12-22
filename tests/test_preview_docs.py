"""Offline checks for the public preview instructions and navigation."""

from collections import Counter
from pathlib import Path
import json
import re
from urllib.parse import parse_qs, unquote, urlsplit
import unittest

ROOT = Path(__file__).resolve().parents[1]
README = (ROOT / "README.md").read_text(encoding="utf-8")
PLAN = (ROOT / "bench/PLAN.md").read_text(encoding="utf-8")


class PreviewDocs(unittest.TestCase):
    def test_example_uses_real_program(self):
        sample = re.search(r"~~~haskell\n(.*?)~~~", README, re.S).group(1)
        source = ROOT / "bench/fasths/fib.hs"
        self.assertEqual(sample, source.read_text(encoding="utf-8"))
        unix = re.search(r"~~~sh\n(.*?)~~~", README, re.S).group(1)
        self.assertLess(unix.index("make verify-deps"), unix.index("\nmake\n"))
        self.assertIn("bin/fhs -O2 bench/fasths/fib.hs -o build/fib", unix)
        self.assertIn("echo 20 | build/fib", unix)

    @staticmethod
    def documents():
        yield from ROOT.glob("*.md")
        for folder in ("bench", "docs", "editors", "qa", "rt", "tools"):
            for path in (ROOT / folder).rglob("*.md"):
                if "build" not in path.relative_to(ROOT).parts:
                    yield path

    def test_source_facts(self):
        version = (ROOT / "src/Fhs/Version.hs").read_text(encoding="utf-8")
        self.assertIn(re.search(r'^fastHsVersion = "([^"]+)"', version, re.M)[1], README)
        n = len(list((ROOT / "lib").rglob("*.hs")))
        self.assertIn(f"**{n} modules**", (ROOT / "docs/LANGUAGE.md").read_text(encoding="utf-8"))

    def test_mircheck_examples_match_the_regression_suite(self):
        reference = (ROOT / "docs/DESIGN.md").read_text(encoding="utf-8")
        cases = re.search(r"checks (\d+) negative cases", reference)[1]
        suite = (ROOT / "tests/run.py").read_text(encoding="utf-8")
        self.assertIn(f"mircheck selftest: {cases}/{cases} rejected as expected", suite)

    def test_english_materials(self):
        # Scope this to authored material. Unicode regression inputs must stay multilingual.
        public = [*self.documents(), *ROOT.glob("site/*"), *ROOT.glob("tools/design/*"),
                  *ROOT.glob("examples/studio3d/*"), *ROOT.glob("examples/llm/*"),
                  *ROOT.glob("bench/kostya/*report.py"), ROOT / "tools/guide.html"]
        for path in public:
            if path.suffix not in {".md", ".js", ".cjs", ".html", ".jsonl", ".svg", ".py"}:
                continue
            data = path.read_text(encoding="utf-8")
            self.assertNotRegex(data, r"[\u3400-\u9fff]|\.zh(?:-CN)?\.md", path.name)
            if path.suffix == ".html":
                self.assertIn('<html lang="en"', data, path.name)

    def test_online_examples_link_to_published_files(self):
        base = "https://fasths-lang.github.io/FastHs/"
        for name in ("", "playground.html", "design.html"):
            self.assertIn("(" + base + name + ")", README)
            self.assertTrue((ROOT / "site" / (name or "index.html")).is_file())
        self.assertTrue((ROOT / "site/.nojekyll").is_file())

    def test_website_links(self):
        base = "https://github.com/fasths-lang/FastHs/"
        for page in (ROOT / "site").glob("*.html"):
            text = page.read_text(encoding="utf-8")
            for link in re.findall(r'(?:href|src)="([^"]+)"', text):
                path = urlsplit(link)
                if path.netloc == "github.com" and "/FastHs" in path.path:
                    self.assertTrue(link.split("#")[0] == base.rstrip("/") or link.startswith(base), link)
                    target = re.match(r"(?:blob|tree)/main/(.+)", link[len(base):])
                    if target:
                        self.assertTrue((ROOT / unquote(target[1].split("#")[0])).exists(), link)
                elif not path.scheme and not path.netloc:
                    target = page.parent / unquote(path.path) if path.path else page
                    self.assertTrue(target.is_file(), (page.name, link))
                    if target.name == "playground.html" and path.fragment.startswith("example="):
                        data = (target.parent / "playground-data.js").read_text(encoding="utf-8")
                        cases = json.loads(data.split("const PLAYGROUND = ", 1)[1].strip().removesuffix(";"))["cases"]
                        self.assertIn(parse_qs(path.fragment)["example"][0], list(cases))
                    elif path.fragment and target.suffix in (".html", ".svg"):
                        self.assertIn(f'id="{path.fragment}"', target.read_text(encoding="utf-8"), link)

    def test_english_tutorial_data(self):
        tickets = (ROOT / "examples/llm/tickets.jsonl").read_text(encoding="utf-8").splitlines()
        rows = list(map(json.loads, tickets))
        counts = Counter((t["split"], t["label"]) for t in rows)
        self.assertEqual(counts, {(s, c): n for s, n in (("train", 4), ("test", 2)) for c in "ABC"})
        texts = {t["text"].strip() for t in rows}
        self.assertNotIn("", texts)
        self.assertEqual(len(texts), len(rows))
        self.assertIn(tickets[0], (ROOT / "docs/QWEN_LORA.md").read_text(encoding="utf-8"))

    def test_document_links(self):
        for document in self.documents():
            name = document.relative_to(ROOT)
            links = re.findall(r"\]\((?!https?://)([^)]+)\)", document.read_text(encoding="utf-8"))
            for link in links:
                path, _, anchor = link.partition("#")
                target = document.parent / unquote(path) if path else document
                self.assertTrue(target.exists(), (name, link))
                if anchor and target.suffix == ".md":
                    headings = re.findall(r"^#+ (.+)$", target.read_text(encoding="utf-8"), re.M)
                    slugs = [re.sub(r"[^\w -]", "", h.lower()).replace(" ", "-") for h in headings]
                    self.assertIn(anchor, slugs, (name, link))

    def test_benchmark_plan_has_independent_checks(self):
        cases = [line.strip("|").split("|") for line in PLAN.splitlines()
                 if re.match(r"\| [A-Z]\d\d ", line)]
        ids = Counter(row[0] for row in cases)
        self.assertTrue(ids and max(ids.values()) == 1)
        self.assertEqual({row[1].strip() for row in cases}, {"P0", "P1", "P2"})
        for row in cases:
            self.assertEqual(len(row), 7)
            self.assertTrue(all(item.strip() for item in row))


if __name__ == "__main__":
    unittest.main()
