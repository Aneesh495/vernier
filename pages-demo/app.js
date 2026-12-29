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
fetch("capture.json").then(r=>{if(!r.ok)throw Error();return r.json()}).then(d=>{
  if(d.schema!=="vernier-contained-v1")throw Error();
  $("source").textContent="Installed source "+d.source.slice(0,12)+" · 4 verified fictional workloads";
  for(const f of d.fixtures){const opt=elem("option","",names[f.id]);opt.value=f.id;$("case").append(opt);}
  $("case").onchange=()=>render(d.fixtures.find(f=>f.id===$("case").value));render(d.fixtures[0]);
}).catch(()=>{$("source").textContent="Native evidence unavailable. Refresh to retry.";$("case").disabled=true;});
