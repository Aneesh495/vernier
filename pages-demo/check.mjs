import assert from "node:assert/strict";import fs from "node:fs";import {chromium} from "playwright";
const d=JSON.parse(fs.readFileSync(process.argv[2],"utf8")),url=process.argv[3];assert.ok(Array.isArray(d.comparisons),"Native capture lacks structural trace comparison evidence");assert.equal(d.comparisons.length,2);const browser=await chromium.launch({headless:true});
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
  }
  assert.deepEqual(await p.locator("#comparison-case option").evaluateAll(es=>es.map(e=>e.value)),d.comparisons.map(f=>f.id));
  for(const f of d.comparisons){
    await p.locator("#comparison-case").selectOption(f.id);
    const result=f.report;
    assert.equal(await p.locator("#diff-summary").textContent(),result.matched.length+" matched · "+result.added.length+" added · "+result.removed.length+" removed");
    assert.deepEqual(await p.locator("#diff-rows .diff-row").evaluateAll(es=>es.map(e=>[e.dataset.path,e.dataset.before,e.dataset.after,e.dataset.delta,e.querySelector(".diff-ratio").textContent])),result.matched.map(r=>[r.context.map(x=>x.operation+" ["+x.ordinal+"]").join(" / "),String(r.duration_a_nanos),String(r.duration_b_nanos),String(r.delta_nanos),r.ratio===null?"ratio unavailable":r.ratio+"×"]));
    for(const k of ["added","removed"])assert.deepEqual(await p.locator("#diff-"+k+" li[data-span]").evaluateAll(es=>es.map(e=>e.dataset.span)),result[k].map(x=>x.span_id));
    assert.equal(await p.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
  }assert.deepEqual(errors,[]);await p.close();
  for(const mode of ["unavailable","missing-comparison"]){
    const bad=await browser.newPage({viewport});const faults=[];bad.on("pageerror",e=>faults.push(String(e)));
    await bad.route("**/capture.json",route=>mode==="unavailable"?route.fulfill({status:503,body:"Unavailable"}):route.fulfill({status:200,contentType:"application/json",body:JSON.stringify({schema:d.schema,source:d.source,fixtures:d.fixtures})}));
    await bad.goto(url);await bad.getByText("Native evidence unavailable. Refresh to retry.").waitFor();
    assert.equal(await bad.locator("#case").isDisabled(),true);assert.equal(await bad.locator("#comparison-case").isDisabled(),true);
    assert.equal(await bad.locator("#intervals .row").count(),0);assert.equal(await bad.locator("#diff-rows .diff-row").count(),0);
    assert.deepEqual(faults,[]);await bad.close();
  }
}}finally{await browser.close()}
console.log("Vernier native ownership: 4 interval and 2 trace comparison fixtures, two viewports, native rows verified, unavailable and incomplete receipt rejection");
