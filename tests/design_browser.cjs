// Use NODE_PATH to select a local playwright-core and CHROMIUM_PATH for Edge or Chrome.
const { chromium } = require("playwright-core");
const { execFileSync } = require("node:child_process");
const { pathToFileURL } = require("node:url");
const path = require("node:path");
const fs = require("node:fs");
const assert = require("node:assert/strict");
const root = path.resolve(__dirname,"..");
const example = path.join(root,"examples/design");
const out = path.join(root,"build/design-web");
fs.mkdirSync(out,{recursive:true});
const file = name => path.join(out,name);
const cmd = (...args) => execFileSync(path.join(root,process.platform==="win32"?"bin/fhs.exe":"bin/fhs"),
  ["design",...args],{cwd:example,encoding:"utf8",env:{...process.env,FASTHS_DIR:root}});
async function test(){
  cmd("graph","Render.fhi","--entry=toneMap","--html",file("interface.html"));
  cmd("graph","Delivery.hs","--entry=final","--with-implementations","--html",file("flow.html"));
  cmd("rewire","Delivery.hs","--entry=final","--from=Delivery.final/let:raw",
      "--to=Delivery.final/return#1","--html",file("comparison.html"));
  const browser=await chromium.launch({headless:true,executablePath:process.env.CHROMIUM_PATH});
  try{
    const errors=[],remote=[];
    const page=await browser.newPage({viewport:{width:1400,height:850}});
    page.setDefaultTimeout(3500);
    page.on("pageerror",e=>errors.push(e.message));
    page.on("request",r=>{if(/^https?:/.test(r.url()))remote.push(r.url())});
    const open=name=>page.goto(pathToFileURL(file(name+".html")).href);
    async function download(id,filename) {
      const waiting=page.waitForEvent("download");
      await page.click(id);
      const item=await waiting;
      await item.saveAs(file(filename));
      return JSON.parse(fs.readFileSync(file(filename)));
    }
    await open("interface");
    assert.equal(await page.locator(".wire.candidate").count(),2);
    await page.click("#draftButton");
    for(const fn of ["trace","guides","denoise","toneMap"]){
      await page.selectOption("#addFn","Render."+fn);
      await page.click("#addStep");
      if(fn==="guides") await page.selectOption('[aria-label="v2 argument 1"]',"p1_1");
      if(fn==="denoise"){
        await page.selectOption('[aria-label="v3 argument 1"]',"v1");
        await page.selectOption('[aria-label="v3 argument 2"]',"v2");
      }
      if(fn==="toneMap") await page.selectOption('[aria-label="v4 argument 1"]',"v3");
    }
    const draft=await download("#saveDraft","draft.json");
    assert.deepEqual(draft.inputs,["p1_1","p1_2"]);
    assert.match(cmd("compose","Render.fhi","--draft",file("draft.json")),/Render\.toneMap v3/);
    await page.click("#closeDraft");
    await open("flow");
    assert.equal(await page.locator(".wire").count(),7);
    await page.click('[data-id="Delivery.final/let:clean"]');
    await page.locator("#inspect .contact").nth(1).click();
    assert.match(await page.locator("#inspect").innerText(),/aux → denoise #2/);
    const task=await download("#inspect .primary","task.json");
    assert.equal(task.function,"Render.denoise");
    assert.equal(task.calls[0].inputs.length,2);
    await page.click('[data-id="Delivery.final/return"]');
    await page.locator("#inspect .contact").first().click();
    await page.locator("#inspect .contact").first().click();
    assert.match(await page.locator("#inspect").innerText(),/design rewire/);
    await open("comparison");
    await page.click("[data-mode=depth]");
    assert.equal(await page.locator(".plane").count(),2);
    assert.equal(await page.locator(".changed").count(),1);
    assert.equal(await page.locator(".original").count(),1);
    await page.click('[data-version="1"] [data-id="Delivery.final/return"]');
    assert.match(await page.locator("#inspect").innerText(),/← clean/);
    await page.focus("#yaw");
    await page.keyboard.press("End");
    assert.match(await page.locator(".plane").first().getAttribute("style"),/rotateZ\(18deg\)/);
    for(const width of [1440,1040,840,390,320]){
      await page.setViewportSize({width,height:900});
      for(const m of ["flow","api","depth"]){
        await page.click("[data-mode="+m+"]");
        await page.click("#fit");
        assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth>window.innerWidth),false);
        assert(await page.locator(".node").count());
      }
    }
    assert.deepEqual(errors,[]);assert.deepEqual(remote,[]);
    console.log("Design review: offline graph, compose round-trip, task export, rewire, 3D and 15 layouts passed");
  }finally{await browser.close()}
}
test().catch(e=>{console.error(e);process.exitCode=1});
