import assert from "node:assert/strict";import fs from "node:fs";import {chromium} from "playwright";
const d=JSON.parse(fs.readFileSync(process.argv[2],"utf8")),url=process.argv[3];const browser=await chromium.launch({headless:true});
try{for(const viewport of [{width:1280,height:720},{width:375,height:812}]){
  const p=await browser.newPage({viewport});let errors=[];p.on("pageerror",e=>errors.push(String(e)));await p.goto(url);await p.locator("#case option").first().waitFor({state:"attached"});
  assert.deepEqual(await p.locator("#case option").evaluateAll(es=>es.map(e=>e.value)),d.fixtures.map(f=>f.id));
  for(const f of d.fixtures){await p.locator("#case").selectOption(f.id);
    const a=await p.locator("#intervals .row").evaluateAll(es=>es.map(e=>[e.dataset.span,e.dataset.selected,e.lastElementChild.textContent]));
    assert.deepEqual(a,f.spans.map(s=>[s.name,String(s.selected),s.start+"–"+s.end]));
    assert.equal(await p.locator("#duration").textContent(),f.duration+" ticks");
    assert.deepEqual(await p.locator("#partition [role=listitem]").evaluateAll(es=>es.map(e=>[e.getAttribute("aria-label"),e.dataset.start,e.dataset.end,e.dataset.type,e.style.width])),f.segments.map(s=>[s.name+" "+s.start+"–"+s.end+" "+s.type,String(s.start),String(s.end),s.type,100*(s.end-s.start)/f.duration+"%"]));
    assert.deepEqual(await p.locator("#attrs .attribute").evaluateAll(es=>es.map(e=>[e.dataset.name,e.querySelector("strong").textContent])),f.attributions.map(a=>[a.name,a.duration+" ticks"]));
    assert.equal(await p.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
  }assert.deepEqual(errors,[]);await p.close();
}}finally{await browser.close()}
console.log("Vernier native ownership: 4 fixtures, two viewports, all intervals, segments and attributions verified");
