"""Offline browser checks and Linux native differential tests for the playground."""

import json
import os
from pathlib import Path
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "tools"))
import playground as pg


def expected(name, n, profile):
    if name == "effects":
        return str(n * n)
    if name == "fib":
        if profile == "guard" and n > 4:
            return "recursion limit exceeded"
        a, b = 0, 1
        for _ in range(n):
            a, b = b, a + b
        return str(a)
    if name == "loop":
        return str(sum(i * (i % 7) for i in range(n + 1)))

    def steps(i):
        count = 0
        while i > 1:
            i = i // 2 if i % 2 == 0 else 3 * i + 1
            count += 1
        return count

    return str(max(map(steps, range(1, n + 1)), default=0))


def snapshot():
    content = pg.DATA.read_text(encoding="utf-8")
    return json.loads(content.split("const PLAYGROUND = ", 1)[1].strip().removesuffix(";"))


class Snapshot(unittest.TestCase):
    def test_console_contracts_and_rejections(self):
        cases = snapshot()["cases"]
        self.assertIn("effects", list(cases))
        for name, case in cases.items():
            with self.subTest(case=name):
                self.assertNotRegex(case["source"], r"\bIO\b")
                self.assertEqual(case["source"].count("main :: Effect [Console] ()"), 1)
                self.assertTrue(case["missingConsole"].startswith(Path(case["path"]).name + ":"))
                self.assertIn("effect mismatch: Effect [Console] is not a subset of Effect []",
                              case["missingConsole"])
        self.assertIn("Effect [] Int", cases["effects"]["source"])
        self.assertIn("Effect e Int -> Effect [Console, e] ()", " ".join(cases["effects"]["source"].split()))

    def test_sources_ir_and_decisions(self):
        data = snapshot()
        self.assertEqual(set(data["cases"]), set(pg.EXAMPLES))
        for name, case in data["cases"].items():
            self.assertEqual(case["path"], pg.EXAMPLES[name][4])
            source = (ROOT / case["path"]).read_bytes()
            self.assertEqual(case["source"].encode(), source)
            self.assertEqual(list(case["builds"]), pg.EXAMPLES[name][3])
            for key, build in case["builds"].items():
                self.assertEqual(pg.PROFILES[key], build["flags"])
                report = build["report"]
                self.assertEqual(report["source_sha256"], pg.digest(source))
                self.assertEqual(report["ir_sha256"], pg.digest(build["ir"].encode()))
                self.assertNotIn("output", report)
                stack = report["native_stack"]
                if (name, key) == ("fib", "plain"):
                    self.assertFalse(report["binary_written"])
                    self.assertEqual(stack["status"], "unsupported")
                    self.assertNotIn("wasm", build)
                    self.assertNotIn("assembly", build)
                    continue
                self.assertEqual(stack["status"], "proven")
                self.assertTrue(report["binary_written"])
                self.assertEqual(report["binary_sha256"], stack["candidate_sha256"])
                entry = stack["entries"]["fast_main"]
                self.assertEqual(entry["bytes"] + stack["host_reserve_bytes"],
                                 entry["required_stack_bytes"])
                self.assertIn("<fast_main>:", build["assembly"])
                self.assertTrue(build["wasm"].startswith("AGFzbQ"))


class Browser(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        from playwright.sync_api import sync_playwright
        cls.playwright = sync_playwright().start()
        cls.addClassCleanup(cls.playwright.stop)
        cls.browser = cls.playwright.chromium.launch(executable_path=os.environ.get("CHROME"))
        cls.addClassCleanup(cls.browser.close)

    def setUp(self):
        self.errors = []
        self.page = self.browser.new_page()
        self.addCleanup(self.page.close)
        self.page.on("pageerror", lambda error: self.errors.append(str(error)))
        self.page.route("https://**/*", lambda route: route.abort())
        self.page.goto((pg.SITE / "playground.html").as_uri())

    def tearDown(self):
        self.assertEqual(self.errors, [])

    def test_public_guides_and_example_controls(self):
        page = self.page
        for name in ("playground", "llm", "qwen", "index"):
            page.goto((pg.SITE / (name + ".html")).as_uri())
            for width in (320, 375, 768, 861, 1280):
                page.set_viewport_size({"width": width, "height": 820})
                self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), width,
                                     (name, width))
        for tab, value in (("cpu", "333833500"), ("gpu", "[7.0,10.0,15.0,22.0]"), ("hello", "6765")):
            page.locator(f'button[aria-controls="{tab}"]').click()
            self.assertEqual(page.locator("#result").inner_text(), value)
            self.assertTrue(page.locator("#" + tab).is_visible())
        page.locator('button[aria-controls="win"]').click()
        self.assertTrue(page.locator("#windows-note").is_visible())
        page.locator('button[aria-controls="unix"]').click()
        self.assertIn("make verify-deps", page.locator("#unix").inner_text())
        page.select_option("#size", "32")
        before = page.locator("#verdict").inner_text()
        page.locator("#copies").check()
        self.assertNotEqual(page.locator("#verdict").inner_text(), before)
        page.set_viewport_size({"width": 375, "height": 820})
        page.locator(".menu").click()
        self.assertTrue(page.locator("#nav").is_visible())
        page.keyboard.press("Escape")
        self.assertFalse(page.locator("#nav").is_visible())
        page.locator(".actions .primary").click()
        self.assertTrue(page.url.endswith("/playground.html"))

    def test_effects_from_home_to_playground(self):
        page = self.page
        page.goto((pg.SITE / "index.html").as_uri())
        page.click('[data-show="effects"]')
        self.assertTrue(page.is_visible("#effects"))
        self.assertTrue(page.is_visible('[data-about="effects"]'))
        self.assertEqual(page.inner_text("#result"), "144")
        page.click('[data-about="effects"] a[href^="playground.html"]')
        page.wait_for_selector('#example option[value="effects"]', state="attached")
        self.assertEqual(page.input_value("#example"), "effects")
        self.assertEqual(page.inner_text("#answer"), "144")
        for width in (320, 375, 768, 1280):
            page.set_viewport_size({"width": width, "height": 820})
            self.assertTrue(page.locator("#listing").evaluate("el => el.scrollWidth <= el.clientWidth"), width)
        page.fill("#input", "0")
        page.click("#run")
        self.assertEqual(page.inner_text("#answer"), "0")
        for key, case in snapshot()["cases"].items():
            page.select_option("#example", key)
            self.assertIn("main :: Effect [Console] ()", page.inner_text("#code"))
            self.assertTrue(page.is_visible("#effect-check"))
            self.assertFalse(page.is_visible("#diagnostic"))
            page.click("#effect-check summary")
            self.assertEqual(page.inner_text("#diagnostic"), case["missingConsole"])
            self.assertIn("main :: Effect [] ()", page.inner_text("#effect-check"))
            with page.expect_download() as download:
                page.click("#download-code")
            self.assertEqual(download.value.path().read_bytes().decode(), case["source"])
            self.assertEqual(page.inner_text("#answer"), expected(key, case["initial"], "optimized"))

    def test_ubuntu_install_and_source_copy_are_independent(self):
        page = self.page
        page.emulate_media(reduced_motion="reduce")
        page.goto((pg.SITE / "index.html").as_uri())
        page.evaluate("""Object.defineProperty(navigator, 'clipboard', {
            value: {writeText: async text => { window.copied = text; }}
        })""")
        page.evaluate("document.fonts.ready")
        for width in (320, 375, 721, 861, 1280, 1440, 1920):
            page.set_viewport_size({"width": width, "height": 820})
            self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), width)
            self.assertTrue(page.locator("#ppa").evaluate("el => el.scrollWidth <= el.clientWidth"))
            # The rotated FastHs wordmark extends into the line above it on wide screens.
            self.assertTrue(page.locator('.release a').evaluate("""link => {
                const r = link.getBoundingClientRect();
                return [.1, .5, .9].every(x => [.1, .5, .9].every(y =>
                    link.contains(document.elementFromPoint(r.x + x*r.width, r.y + y*r.height))));
            }"""), width)
        page.click('.release a[href="#ubuntu"]')
        page.wait_for_url("**/index.html#ubuntu")
        self.assertTrue(page.is_visible('#ubuntu a[href$="/+packages"]'))
        self.assertEqual(page.inner_text("#ubuntu .output code"), "42")
        for key in ("win", "unix"):
            page.click(f'button[aria-controls="{key}"]')
            page.click("#source [data-copy]")
            self.assertEqual(page.evaluate("window.copied"), page.text_content(f"#{key} code"))
            page.click("#ubuntu [data-copy]")
            self.assertEqual(page.evaluate("window.copied"), page.text_content("#ppa code"))
            self.assertEqual(page.inner_text("#source .output code"), "6765")

    def test_logo_moves_throughout_the_cycle_without_hover(self):
        page = self.page
        page.emulate_media(reduced_motion="no-preference")
        page.goto((pg.SITE / "index.html").as_uri())
        logo = page.locator(".emblem svg")
        for width in (1440, 393):
            page.set_viewport_size({"width": width, "height": 850})
            self.assertFalse(logo.evaluate("el => el.matches(':hover')"))
            # Seek the CSS timeline in 17 ms steps so a slow CI host cannot hide a long rest.
            spans = logo.evaluate("""async el => {
                const [motion] = el.getAnimations();
                await motion.ready;
                const {duration, iterations} = motion.effect.getTiming();
                if (iterations !== Infinity || motion.playState !== 'running') return [];
                motion.pause();
                const spans = [];
                for (let t = 0; t < duration; t += 100) {
                    const offsets = [];
                    for (let sample = 0; sample < 200; sample += 17) {
                        motion.currentTime = t + sample;
                        offsets.push(new DOMMatrix(getComputedStyle(el).transform).m41);
                    }
                    spans.push(Math.max(...offsets) - Math.min(...offsets));
                }
                motion.play();
                return spans;
            }""")
            self.assertTrue(spans)
            self.assertGreater(min(spans), 1, width)
        page.click(".motion")
        self.assertEqual(logo.evaluate("el => getComputedStyle(el).animationPlayState"), "paused")

    def test_click_logo_to_pause_and_resume(self):
        page = self.page
        page.emulate_media(reduced_motion="no-preference")
        page.goto((pg.SITE / "index.html").as_uri())
        button = page.locator(".emblem")
        self.assertEqual(button.evaluate("el => el.tagName"), "BUTTON")
        self.assertFalse(button.evaluate("el => Boolean(el.closest('[aria-hidden=true]'))"))
        logo = button.locator("svg")
        # Four full swings per cycle. Keep the rate above the old 12.7 Hz.
        self.assertLess(logo.evaluate("el => el.getAnimations()[0].effect.getTiming().duration"), 250)
        for width in (1440, 393):
            page.set_viewport_size({"width": width, "height": 850})
            button.click()
            self.assertEqual(button.get_attribute("aria-pressed"), "false")
            self.assertEqual(page.get_attribute(".motion", "aria-pressed"), "false")
            frozen = logo.evaluate("""async el => {
                const layers = el.getAnimations({subtree: true});
                await Promise.all(layers.map(a => a.ready));
                const times = layers.map(a => a.currentTime);
                await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)));
                return layers.length > 0 && layers.every((a, i) =>
                    a.playState === "paused" && times[i] === a.currentTime);
            }""")
            self.assertTrue(frozen)
            button.click()
            self.assertEqual(button.get_attribute("aria-pressed"), "true")
            self.assertEqual(page.get_attribute(".motion", "aria-pressed"), "true")
            self.assertTrue(logo.evaluate(
                "el => el.getAnimations({subtree:true}).every(a => a.playState === 'running')"))
        button.press("Space")
        page.reload()
        self.assertEqual(button.get_attribute("aria-pressed"), "false")
        page.click(".motion")
        self.assertEqual(button.get_attribute("aria-pressed"), "true")
        page.emulate_media(reduced_motion="reduce")
        page.wait_for_selector(".emblem:disabled")
        self.assertEqual(button.get_attribute("aria-pressed"), "false")
        self.assertEqual(logo.evaluate("el => el.getAnimations({subtree:true}).length"), 0)

    def test_site_motion_charts_and_design(self):
        page = self.page
        page.emulate_media(reduced_motion="no-preference")
        page.goto((pg.SITE / "index.html").as_uri())
        self.assertEqual(page.get_attribute(".motion", "aria-pressed"), "true")
        page.click(".motion")
        page.reload()
        self.assertEqual(page.get_attribute(".motion", "aria-pressed"), "false")
        page.click(".motion")
        page.emulate_media(reduced_motion="reduce")
        page.wait_for_selector(".motion:disabled")
        self.assertEqual(page.locator(".emblem svg").evaluate(
            "el => getComputedStyle(el).animationName"), "none")
        page.evaluate("document.fonts.ready")
        for width in (320, 375, 393, 721, 880, 920, 1101, 1280, 1301, 1440):
            page.set_viewport_size({"width": width, "height": 840})
            self.assertLessEqual(page.evaluate("document.documentElement.scrollWidth"), width)
            for label in page.locator(".constellation span").all():
                self.assertTrue(label.evaluate(
                    "el => el.clientHeight < 2 * parseFloat(getComputedStyle(el).lineHeight)"), width)
            if width > 720:
                self.assertTrue(page.locator(".constellation a").evaluate_all("""links => {
                    const boxes = links.map(link => link.getBoundingClientRect());
                    return boxes.every((box, i) => box.right <= innerWidth &&
                        (!i || boxes[i-1].right + 6 <= box.left));
                }"""), width)
        for key in ("cpu", "hello", "gpu", "design"):
            page.click(f'[data-show="{key}"]')
            self.assertTrue(page.is_visible("#" + key))
            self.assertTrue(page.is_visible(f'[data-about="{key}"]'))
        self.assertEqual(page.locator("#workload option").count(), 11)
        page.select_option("#workload", "sieve")
        self.assertIn("12.372 ms", page.inner_text("#cpu-chart"))
        self.assertIn("11.973 ms", page.inner_text("#cpu-chart"))
        page.select_option("#size", "1024")
        self.assertIn("42.41", page.inner_text("#verdict"))
        page.check("#copies")
        self.assertIn("5.69", page.inner_text("#verdict"))
        page.select_option("#size", "32")
        self.assertIn("CPU was", page.inner_text("#verdict"))
        page.click('a[href="design.html"]')
        for mode, count in (("flow", 7), ("api", 3), ("depth", 14)):
            page.click(f'[data-mode="{mode}"]')
            self.assertEqual(page.locator(".node:visible").count(), count)
        page.click(".brand")
        self.assertTrue(page.url.endswith("/index.html#features"))

    def test_native_and_browser(self):
        page = self.page
        for name, case in snapshot()["cases"].items():
            page.select_option("#example", name)
            for key, build in case["builds"].items():
                page.select_option("#profile", key)
                with self.subTest(case=name, profile=key), tempfile.TemporaryDirectory() as tmp:
                    path = Path(tmp)
                    src = ROOT / case["path"]
                    (path / src.name).write_bytes(src.read_bytes())
                    exe = path / "app"
                    result = pg.command([pg.FHS, "--json", *build["flags"], src.name,
                                         "-o", exe.name], path)
                    self.assertEqual(result.returncode, 0 if "wasm" in build else 2,
                                     result.stderr)
                    live = json.loads(result.stdout)
                    self.assertEqual(live["ir_sha256"], build["report"]["ir_sha256"])
                    if "wasm" not in build:
                        self.assertFalse(exe.exists())
                        self.assertEqual(page.inner_text("#answer"), "Build refused")
                        self.assertTrue(page.is_disabled("#run"))
                        self.assertTrue(page.is_disabled('[data-view="assembly"]'))
                        self.assertIn("recursive native call", live["reason"])
                        continue
                    self.assertEqual(pg.digest(exe.read_bytes()),
                                     live["native_stack"]["candidate_sha256"])
                    for n in sorted({0, 1, 2, 4, 5, 19, case["initial"], case["maximum"]}):
                        reference = expected(name, n, key)
                        native = pg.command([exe], path, input=f"{n}\n")
                        guard = reference == "recursion limit exceeded"
                        self.assertEqual(native.returncode, int(guard))
                        self.assertEqual(native.stdout.strip(), "" if guard else reference)
                        self.assertEqual(native.stderr.strip(), reference if guard else "")
                        page.fill("#input", str(n))
                        page.press("#input", "Enter")
                        self.assertEqual(page.inner_text("#answer"), reference, (name, key, n))
                        self.assertEqual(page.inner_text("#decision"), "Proven")

    def test_interactions(self):
        page = self.page
        self.assertEqual(page.inner_text("#answer"), "6765")
        for label, needle in [("ir", "loop_head"), ("assembly", "<fast_main>"),
                              ("report", "binary_sha256"), ("source", "module Fib")]:
            page.click(f'[data-view="{label}"]')
            self.assertIn(needle, page.text_content("#code"))
        page.click("#suggest")
        self.assertEqual(page.inner_text("#decision"), "Refused")
        page.click("#suggest")
        self.assertEqual(page.inner_text("#answer"), "6765")
        page.click("#suggest")
        self.assertEqual(page.inner_text("#answer"), "recursion limit exceeded")
        for value in ("-1", "31", "2.5", ""):
            page.fill("#input", value)
            self.assertTrue(page.is_disabled("#copy-command"))
            self.assertEqual(page.inner_text("#answer"), "Outside input range")
        page.click("#restore")
        page.fill("#input", "7")
        self.assertEqual(page.inner_text("#answer"), "Ready to run")
        page.keyboard.press("Control+Enter")
        self.assertEqual(page.inner_text("#answer"), "13")
        self.assertIn("echo 7", page.inner_text("#command"))
        page.locator(".bound").last.click()
        self.assertEqual(page.inner_text("#answer"), "recursion limit exceeded")
        page.click("#view-report")
        self.assertIn("native_stack", page.text_content("#code"))
        with page.expect_download() as download:
            page.click("#download-code")
        self.assertEqual(json.loads(download.value.path().read_bytes()),
                         snapshot()["cases"]["fib"]["builds"]["guard"]["report"])

    def test_standalone(self):
        with tempfile.TemporaryDirectory() as tmp:
            html = Path(tmp) / "FastHs.html"
            pg.standalone(html)
            offline = html.read_text(encoding="utf-8")
            self.assertNotIn('href="index.html"', offline)
            self.assertNotRegex(offline, r'(?:src|href)="playground(?:-data)?\.(?:js|css)')
            page = self.page
            url = html.as_uri()
            page.goto(url + "#example=loop&build=plain&n=8")
            self.assertTrue(page.is_hidden("#edit"))
            self.assertEqual(page.inner_text("#answer"), expected("loop", 8, "plain"))
            page.goto(url + "#example=__proto__&build=constructor&n=1e12")
            page.wait_for_function("document.getElementById('answer').value === '6765'")
            for width in (320, 375, 768, 820, 1280):
                page.set_viewport_size({"width": width, "height": 780})
                self.assertTrue(page.evaluate("document.documentElement.scrollWidth <= innerWidth"),
                                width)

    def test_local_editor(self):
        page = self.page
        pg.attach_editor(page)
        page.click("#edit")
        page.fill("#draft", "module Main where\nmain = missingName\n")
        page.click("#build")
        page.wait_for_function("document.getElementById('problem').textContent !== ''")
        self.assertTrue(page.is_visible("#studio"))
        self.assertEqual(page.inner_text("#answer"), "6765")
        page.fill("#draft", "module Main where\nimport Test\n")
        page.click("#build")
        page.wait_for_function("document.getElementById('problem').textContent.includes('imports')")
        program = "module Main where\nmain :: Effect [Console] ()\nmain = do\n  x <- readInt\n  printInt (x * 2 + 1)\n"
        page.fill("#draft", program.replace("[Console]", "[]"))
        page.click("#build")
        page.wait_for_function("document.getElementById('problem').textContent.includes('effect mismatch')")
        self.assertTrue(page.is_visible("#studio"))
        page.fill("#draft", program)
        page.click("#build")
        page.wait_for_function("document.getElementById('answer').value === '41'")
        self.assertEqual(page.input_value("#example"), "local")
        self.assertTrue(page.is_hidden("#effect-check"))
        self.assertTrue(page.is_disabled("#share"))
        self.assertIn("Example.hs", page.inner_text("#command"))
        page.fill("#input", "7")
        page.click("#run")
        page.wait_for_function("document.getElementById('answer').value === '15'")
        page.click("#edit")
        self.assertEqual(page.input_value("#draft"), program)
        page.click("#discard")
        page.select_option("#example", "fib")
        self.assertTrue(page.is_visible("#effect-check"))
        self.assertEqual(page.inner_text("#answer"), "6765")
        self.assertFalse(page.is_disabled("#share"))

    def test_editor_stops_slow_code_and_recovers(self):
        page = self.page
        pg.attach_editor(page)
        page.click("#edit")
        page.fill("#draft", """module Main where
spin :: Int -> Int -> Int
spin n x = if n == 0 then x else spin (n-1) (x + x `rem` 7)
main :: Effect [Console] ()
main = do
  x <- readInt
  printInt (spin 100000000000 x)
""")
        page.click("#build")
        page.wait_for_function("document.getElementById('answer').value === 'Run exceeded 2 seconds'")
        self.assertEqual(page.inner_text("#decision"), "Proven")
        page.select_option("#example", "loop")
        self.assertEqual(page.inner_text("#answer"), expected("loop", 100, "optimized"))


if __name__ == "__main__":
    unittest.main()
