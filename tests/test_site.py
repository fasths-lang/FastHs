"""Offline checks for the examples published on GitHub Pages."""
from html import unescape
import json
from pathlib import Path
import re
import sys
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
import site_design

SITE = ROOT / "site"


class Pages(unittest.TestCase):
    def test_design_is_the_review_from_the_compiler(self):
        page = (SITE / "design.html").read_text(encoding="utf-8")
        payload = re.search(r'id="design">(.*?)</script>', page)[1]
        directory = ROOT / "tools/design"
        template = (directory / "review.html").read_text(encoding="utf-8")
        script = (directory / "review.js").read_text(encoding="utf-8")
        review = template.replace("/*__CODE__*/", script).replace("/*__DATA__*/", payload)
        self.assertEqual(page, site_design.render(review))
        self.assertIn('href="index.html#features"', page)
        data = json.loads(payload)
        for name, lines in data["snippets"].items():
            code = (ROOT / "examples/design" / name).read_text(encoding="utf-8")
            rewired = code.replace("in toneMap clean", "in toneMap raw")
            for line, excerpt in lines.items():
                self.assertEqual(rewired.splitlines()[int(line)-1], excerpt)
        for key, value in (("approved", "clean"), ("graph", "raw")):
            edges = data[key]["edges"]
            self.assertEqual([e["source"] for e in edges if e["target"] == "Delivery.final/return"],
                             ["Delivery.final/let:" + value])
        with self.assertRaises(ValueError):
            site_design.render(review.replace("Delivery.final/let:raw", "other"))
        with self.assertRaises(ValueError):
            site_design.render(review.replace("Render.fhi", "private.fhi"))
        with self.assertRaises(ValueError):
            site_design.render(review + "/home/someone/example.hs")


    def test_examples_are_copyable_sources(self):
        home = (SITE / "index.html").read_text(encoding="utf-8")

        def code(tag):
            body = re.search(fr'<pre {tag}[^>]*><code>(.*?)</code>', home, re.S)[1]
            return unescape(re.sub(r"<[^>]+>", "", body))

        for key, path in [("hello", "bench/fasths/fib.hs"), ("effects", "examples/effects/Rows.hs"),
                          ("design", "examples/design/Render.fhi")]:
            self.assertEqual(code(f'id="{key}"'), (ROOT / path).read_text(encoding="utf-8").strip())
        for key in ("hello", "effects", "cpu"):
            self.assertIn("main :: Effect [Console] ()", code(f'id="{key}"'))
        for key in ("hello", "effects", "design", "cpu", "gpu"):
            name = re.search(fr'<pre id="{key}" data-file="([^"]+)"', home)[1]
            self.assertIn(name, code(f'data-shell="{key}"'))
            self.assertIn(f'data-show="{key}"', home)
            self.assertIn(f'data-about="{key}"', home)
        self.assertIn("--recursion-limit=64 matrix.hs", code('data-shell="gpu"'))
        readme = (ROOT / "README.md").read_text(encoding="utf-8")
        for key, language in [("ppa", "bash"), ("win", "powershell"), ("unix", "sh")]:
            snippet = re.search(fr'~~~{language}\n(.*?)~~~', readme, re.S)[1]
            self.assertEqual(code(f'id="{key}"'), snippet.strip())

    def test_ubuntu_ppa_is_scoped_to_the_published_target(self):
        home = (SITE / "index.html").read_text(encoding="utf-8")
        listing = "https://launchpad.net/~rng0/+archive/ubuntu/fasths/+packages"
        for meta in ('name="description"', 'property="og:description"'):
            description = re.search(fr'<meta {meta} content="([^"]+)"', home)[1]
            self.assertIn("Ubuntu", description)
            self.assertIn("PPA", description)
        ubuntu = home.split('id="ubuntu"', 1)[1].split('id="source"', 1)[0]
        for text in (listing, "24.04 LTS", "amd64", "Noble", "Published"):
            self.assertIn(text, ubuntu)
        self.assertIn(listing, (ROOT / "README.md").read_text(encoding="utf-8"))
        self.assertIn('href="#ubuntu"', home)
        commands = re.search(r'<pre id="ppa"[^>]*><code>(.*?)</code>', ubuntu, re.S)[1]
        self.assertEqual(commands.splitlines(), [
            "sudo add-apt-repository ppa:rng0/fasths", "sudo apt update",
            "sudo apt install fasths", "fhs --version", "fhsi -q -e '6 * 7'",
        ])

    def test_local_assets_and_motion(self):
        home = (SITE / "index.html").read_text(encoding="utf-8")
        css = (SITE / "home.css").read_text(encoding="utf-8")
        for asset in re.findall(r'url\("([^"]+)"\)', css):
            self.assertTrue((SITE / asset).is_file(), asset)
            if asset.endswith(".woff2"):
                self.assertTrue((SITE / asset.replace(".woff2", "-license.txt")).is_file())
        self.assertNotIn("icons.svg#", home)
        self.assertIn("prefers-reduced-motion", css)
        self.assertNotRegex(home, r'<script[^>]+src="https?://')
        self.assertEqual(len(set(re.findall(' id="([^"]+)"', home))), home.count(' id="'))


if __name__ == "__main__":
    unittest.main()
