"""Offline checks for the examples published on GitHub Pages."""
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


if __name__ == "__main__":
    unittest.main()
