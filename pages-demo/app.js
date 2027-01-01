"use strict";
const $=id=>document.getElementById(id), names={parallel:"Parallel children",gap:"Unobserved interior gap",overlap:"Partial overlap",tie:"Equal-finish tie"};
const elem=(tag,cls,txt)=>{const e=document.createElement(tag);if(cls)e.className=cls;if(txt!==undefined)e.textContent=txt;return e;};
function render(f){
  $("duration").textContent=f.duration+" ticks";
  $("intervals").replaceChildren();$("partition").replaceChildren();$("attrs").replaceChildren();
  for(const s of f.spans){
    const row=elem("div","row"), label=elem("span","",s.name+(s.selected?" ★":"")), track=elem("div","track"), bar=elem("div","bar "+s.name+(s.selected?" selected":""));
    bar.style.marginLeft=(100*s.start/f.duration)+"%";bar.style.width=(100*(s.end-s.start)/f.duration)+"%";bar.textContent=(s.end-s.start);
    row.dataset.span=s.name;row.dataset.selected=String(s.selected);track.append(bar);row.append(label,track,elem("span","",s.start+"–"+s.end));$("intervals").append(row);
  }
  for(const s of f.segments){
    const b=elem("div","bar "+s.name+(s.type==="wait"?" wait":""),(s.end-s.start));
    b.style.width=100*(s.end-s.start)/f.duration+"%";b.setAttribute("role","listitem");
    b.setAttribute("aria-label",s.name+" "+s.start+"–"+s.end+" "+s.type);
    b.dataset.start=s.start;b.dataset.end=s.end;b.dataset.type=s.type;$("partition").append(b);
  }
  for(const a of f.attributions){const b=elem("div","attribute "+a.name);b.dataset.name=a.name;b.append(elem("span","",a.name),elem("strong","",a.duration+" ticks"));$("attrs").append(b);}
}
const diffNames={context:"Same query under different parents",replacement:"Parent operation replaced"};
function renderDiff(f){
  const d=f.report;
  $("diff-summary").textContent=d.matched.length+" matched · "+d.added.length+" added · "+d.removed.length+" removed";
  $("diff-rows").replaceChildren();$("diff-added").replaceChildren();$("diff-removed").replaceChildren();
  for(const row of d.matched){
    const path=row.context.map(s=>s.operation+" ["+s.ordinal+"]").join(" / ");
    const item=elem("div","diff-row");item.setAttribute("role","listitem");
    item.dataset.path=path;item.dataset.before=row.duration_a_nanos;item.dataset.after=row.duration_b_nanos;item.dataset.delta=row.delta_nanos;
    const title=elem("div","diff-path",path), metric=elem("div","diff-values"), delta=elem("strong",row.delta_nanos>0?"worse":row.delta_nanos<0?"better":"flat",(row.delta_nanos>0?"+":"")+row.delta_nanos+" ns");
    metric.append(elem("span","",row.duration_a_nanos+" → "+row.duration_b_nanos+" ns"),delta,elem("span","diff-ratio",row.ratio===null?"ratio unavailable":row.ratio+"×"));
    item.append(title,metric);$("diff-rows").append(item);
  }
  for(const [id,values] of [["diff-added",d.added],["diff-removed",d.removed]]){
    for(const s of values){const li=elem("li","",s.service+" · "+s.operation);li.dataset.span=s.span_id;$(id).append(li);}
    if(values.length===0)$(id).append(elem("li","muted","None"));
  }
}
fetch("capture.json").then(r=>{if(!r.ok)throw Error();return r.json()}).then(d=>{
  if(d.schema!=="vernier-contained-v1" || typeof d.source!=="string" || !Array.isArray(d.fixtures) || d.fixtures.length!==4 || !Array.isArray(d.comparisons) || d.comparisons.length!==2)throw Error("Invalid native evidence");
  $("source").textContent="Installed source "+d.source.slice(0,12)+" · 4 verified fictional workloads";
  for(const f of d.fixtures){const opt=elem("option","",names[f.id]);opt.value=f.id;$("case").append(opt);}
  $("case").onchange=()=>render(d.fixtures.find(f=>f.id===$("case").value));render(d.fixtures[0]);
  for(const f of d.comparisons){const opt=elem("option","",diffNames[f.id]);opt.value=f.id;$("comparison-case").append(opt);}
  $("comparison-case").onchange=()=>renderDiff(d.comparisons.find(f=>f.id===$("comparison-case").value));renderDiff(d.comparisons[0]);
}).catch(()=>{$("source").textContent="Native evidence unavailable. Refresh to retry.";$("case").disabled=true;$("comparison-case").disabled=true;$("diff-summary").textContent="Native comparison unavailable."});
