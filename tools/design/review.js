"use strict";
(() => {
  const $ = s => document.querySelector(s);
  const {graph,approved,snippets} = JSON.parse($("#design").textContent);
  const dict = (list, k="id") => new Map(list.map(x => [x[k],x]));
  const fns = dict(graph.functions), nodes = dict(graph.nodes);
  const text = (tag, s, cls) => {
    const x = document.createElement(tag);
    if (s !== undefined) x.textContent = s;
    if (cls) x.className = cls;
    return x;
  };
  const short = id => id.split(".").pop();
  const compact = s => (s || "?").replace(/(?:[A-Z][\w']*\.)+([A-Z][\w']*)/g, "$1");
  const states = {implemented:"Implemented", missing:"Pending", foreign:"External binding"};
  const marks = {pending:"Awaiting acceptance", passed:"Tests passed", stale:"Evidence out of date", proven:"Contract proved", failed:"Acceptance failed"};
  const stage = $("#canvas"), world = $("#world"), info = $("#inspect");
  const edgeKey = e => e.target+"#"+e.port;
  const changed = new Set((graph.review?.changes || []).filter(c => c.item.startsWith("input ")).map(c=>c.item.slice(6)));
  const button = (name, fn, cls) => {
    const b = text("button",name,cls); b.onclick = fn; return b;
  };
  let mode = nodes.size ? (approved ? "depth" : "flow") : "api";
  let focus = graph.nodes.find(n=>n.id.endsWith("/return"))?.id || graph.nodes[0]?.id;
  let selected = nodes.get(focus)?.function || graph.entry || graph.functions[0]?.id;
  let port=1, edge=null, which=graph, scale=1, tx=0, ty=0, width=0, height=0;
  document.title = (graph.entry || graph.module)+" · FastHs Design";
  $("#title").textContent = graph.entry || graph.module;
  $("#summary").append(text("span",fns.size+" functions"),text("span",graph.missing.length+" Pending"));
  $("#status").textContent = graph.review?.reviewRequired?"Awaiting review":graph.unknown.length?"Unverified sources":
    graph.outstanding.length?graph.outstanding.length+" awaiting acceptance":graph.missing.length?graph.missing.length+" Pending":
    graph.review?"Matches approved design":"Implementation linked";
  $("#status").className = graph.review?.reviewRequired || graph.outstanding.length || graph.unknown.length ? "alert" : "muted";
  function download(file, obj) {
    const a = text("a");
    a.href = URL.createObjectURL(new Blob([JSON.stringify(obj,null,2)], {type:"application/json"}));
    a.download = file;
    a.click();
    setTimeout(()=>URL.revokeObjectURL(a.href),1000);
  }
  $("#download").onclick=()=>download("design.json",graph);
  // A draft is transient. Only 'design compose' emits the checked .hs source.
  const api = graph.modules.find(m=>m.name===graph.module && m.interface);
  if(api && api.exports.length) {
    const draft = {version:1,interface:api.name,module:"Composition",entry:"final",inputs:[],calls:[],result:""};
    const choose=$("#addFn"), output=$("#returnValue"), steps=$("#steps");
    $("#draftButton").hidden=false;
    for(const id of api.exports) choose.add(new Option(short(id),id));
    $("#draftButton").onclick=()=>{
      if(api.exports.includes(selected)) choose.value=selected;
      update(); $("#draft").showModal();
    };
    $("#closeDraft").onclick=()=>$("#draft").close();
    $("#addStep").onclick=()=>{
      const name="v"+(draft.calls.length+1);
      draft.calls.push({name,function:choose.value,arguments:[]});
      draft.result=name; update();
    };
    $("#undo").onclick=()=>{
      draft.calls.pop();
      draft.result=draft.calls.at(-1)?.name||""; update();
    };
    output.onchange=()=>{draft.result=output.value;update()};
    $("#saveDraft").onclick=()=>download("wiring.json",draft);
    $("#compile").textContent='fhs design compose "' + api.path + '" --draft wiring.json -o Composition.hs';
    function update() {
      output.replaceChildren();steps.replaceChildren();
      const externals=new Map(), values=new Map();
      for(const [i,step] of draft.calls.entries()) {
        const fn=fns.get(step.function), row=text("div","","step");
        row.append(text("b",step.name+" = "+short(fn.id)));
        fn.inputs.forEach((ty,k)=>{
          const external="p"+(i+1)+"_"+(k+1), sel=text("select");
          sel.setAttribute("aria-label",step.name+" argument "+(k+1));
          sel.add(new Option("New input "+external+" · "+compact(ty),external));
          for (const [id,t] of [...externals,...values]) {
            if (t===ty) sel.add(new Option(id+" · "+compact(ty),id));
          }
          if ([...sel.options].some(o=>o.value===step.arguments[k])) sel.value=step.arguments[k];
          step.arguments[k]=sel.value;
          if(sel.value===external) externals.set(external,ty);
          sel.onchange=()=>{step.arguments[k]=sel.value;update()};
          row.append(sel);
        });
        values.set(step.name,fn.output);
        output.add(new Option(step.name+" · "+compact(fn.output),step.name));
        steps.append(row);
      }
      draft.inputs=[...externals.keys()];output.value=draft.result;
      $("#undo").disabled=$("#saveDraft").disabled=output.disabled=!draft.calls.length;
      $("#formula").textContent=draft.calls.length?
        "final "+draft.inputs.join(" ")+" =\n  let "+draft.calls.map(s=>s.name+" = "+[s.function,...s.arguments].join(" ")).join("\n      ")+"\n  in "+draft.result:
        "After adding the first call, connect its return value to a matching argument of a later function.";
    }
  }
  for (const m of graph.modules) {
    const group = text("details"); group.open = true;
    group.append(text("summary", m.name));
    for (const f of graph.functions.filter(f=>f.module===m.name)) {
      const b=button("",()=>{
        const calls=graph.nodes.filter(n=>n.function===f.id);
        selected=f.id; which=graph; port=1; edge=null;
        if (f.id===graph.entry && nodes.size && mode!=="api") focus=graph.entry+"/result";
        else if (calls.length && mode!=="api") focus=calls[0].id;
        else { mode="api"; focus=null; }
        draw(true);
      },"item");
      b.dataset.function=f.id;
      b.append(text("i","","dot "+f.state),text("span",short(f.id)));
      b.title=f.signature+" · "+states[f.state];
      group.append(b);
    }
    $("#tree").append(group);
  }
  const review=$("#review");
  if (graph.review) {
    const {changes,lost}=graph.review;
    review.append(text("h3","Compare with baseline · "+changes.length+" changes"));
    for (const c of changes) {
      const row=text("div",undefined,"line");
      row.append(text("code",c.item),text("del",JSON.stringify(c.before),"muted"),text("span","→"),
                 text("code",JSON.stringify(c.after),"alert"));
      review.append(row);
    }
    for(const f of lost) review.append(text("p",f+" Previous implementation missing","alert"));
  } else {
    review.append(text("h3","Design boundary · "+graph.edges.length+" confirmed links"));
    const m=graph.modules.find(x=>x.name===graph.module);
    review.append(text("p",m.path+"  ·  "+m.revision.slice(0,12),"mono"));
  }
  for(const u of graph.unknown) review.append(text("p","Source not expanded   "+u.reason+" · "+u.node,"alert"));
  for(const job of graph.outstanding) review.append(text("p",marks[job.status]+" · "+job.function+" / "+job.file,"alert"));
  for (const fn of graph.functions) for(const e of fn.evidence||[]) {
    if(["passed","proven"].includes(e.status)) review.append(text("p","✓  "+fn.id+"  ·  "+marks[e.status]+"  ·  "+e.details.length+" items  ·  "+e.file,"good"));
  }

  function section(title) {
    const box=text("section"); box.append(text("h3",title)); info.append(box); return box;
  }
  function location(box, loc, old=false) {
    if(!loc) return;
    box.append(text("p",loc.file+":"+loc.line+":"+loc.column,"mono muted small"));
    const src=!old && snippets[loc.file]?.[loc.line];
    if(src) box.append(text("pre",src.trim()));
  }
  function exportTask(fn) {
    const module=graph.modules.find(m=>m.name===fn.module);
    const calls=graph.nodes.filter(n=>n.function===fn.id).map(n=>({
      id:n.id,location:n.location,
      inputs:graph.edges.filter(e=>e.target===n.id).map(({port,type,source})=>({port,type,source})),
      consumers:graph.edges.filter(e=>e.source===n.id).map(({port,target})=>({port,target}))
    }));
    download(fn.id+".task.json",{function:fn.id,signature:fn.signature,owner:fn.owner||null,
      effectBudget:fn.effects,state:fn.state,revision:module.revision,implementation:module.implementation||
      module.path.replace(/\.fhi$/,".hs"),calls,acceptance:fn.acceptance||[],evidence:fn.evidence||[],
      scope:"Implement this definition. Propose changes to the interface or protected wiring separately."});
  }
  function inspect() {
    info.replaceChildren();
    const old=which!==graph, ns=dict(which.nodes), node=ns.get(focus);
    const fn=dict(which.functions).get(selected);
    if (edge) {
      const box=section(old?"Baseline · Argument sources":"Argument sources");
      box.append(text("h2",ns.get(edge.source).label+" → "+short(ns.get(edge.target).function||"result")+" #"+edge.port));
      box.append(text("pre",edge.type));
      location(box,ns.get(edge.source).location,old);
      location(box,edge.location,old);
      if (!old && ns.get(edge.target).kind==="call") {
        const options=graph.nodes.filter(n=>n.id!==edge.source && n.id!==edge.target && n.output===edge.type &&
            (n.kind==="input"||n.id.endsWith("/let:"+n.label)));
        if(options.length) {
          const panel=section("Matching sources · Compiler check");
          for(const n of options) panel.append(button(n.label,()=>{
            const file=graph.modules.find(m=>m.name===graph.module).path;
            const cmd=["fhs","design","rewire",file,"--entry",graph.entry,"--to",edgeKey(edge),"--from",n.id];
            const code=text("pre",cmd.map(s=>/^[\w./:-]+$/.test(s)?s:JSON.stringify(s)).join(" "));
            panel.querySelector("pre")?.remove(); panel.append(code);
          },"contact"));
        }
      }
    }
    if(!fn) {
      if(node) {
        const b=section("Value"); b.append(text("h2",node.label),text("pre",node.output||"?"));location(b,node.location,old);
      } else if (!edge) section("This module has no functions to display");
      return;
    }
    const head=section(old?"Baseline interface":fn.public?"Public interface":"Internal definition");
    head.append(text("h2",fn.id),text("pre",fn.signature));
    head.append(text("p",states[fn.state]+(fn.owner?" · "+fn.owner:""),fn.state==="implemented"?"good":"muted"));
    head.append(text("p","Effect bound  "+(fn.effects.length?fn.effects.join(", "):"No explicit effects"),"muted small"));
    if(fn.inputs.length) {
      const box=section(mode==="api"?"Input ports · Select to see candidates":"Input ports · Show sources");
      fn.inputs.forEach((ty,i)=>{
        const e=which.edges.find(e=>e.target===focus && e.port===i+1);
        const b=button("#"+(i+1)+"   "+ty+(e?"   ← "+ns.get(e.source).label:""),()=>{
          if(mode==="api") {port=i+1;draw(true);}
          else if(e) selectEdge(e,which);
        },"contact");
        b.disabled=mode!=="api"&&!e;
        b.setAttribute("aria-pressed",String(mode==="api"?port===i+1:!!e && edge===e));
        box.append(b);
      });
      if (mode==="api") box.append(text("p",fn.simple?
        candidates().length+" candidates in this module · No confirmed links yet":"Higher-order and polymorphic links require manual review","muted small"));
    }
    const loc=section("Source location");
    location(loc,fn.location,old);
    if (node && (node.location.file!==fn.location.file || node.location.line!==fn.location.line))
      location(loc,node.location,old);
    if(fn.definition && fn.definition.file!==fn.location.file) location(loc,fn.definition,old);
    const ev=section("Acceptance evidence");
    if(!fn.evidence?.length && !fn.acceptance?.length) ev.append(text("p","No associated acceptance records","muted"));
    for(const item of fn.evidence||[]) {
      ev.append(text("p",marks[item.status]+" · "+item.file,["passed","proven"].includes(item.status)?"good":"alert"));
      for(const test of item.details)
        ev.append(text("p",test.name? (test.passed?"✓ ":"× ")+test.name:JSON.stringify(test),"small"));
    }
    for(const req of fn.acceptance||[]) if(!fn.evidence?.some(e=>e.kind===req.kind&&e.file===req.file))
      ev.append(text("p","Awaiting acceptance · "+req.file,"alert"));
    if(!old) info.append(button("Export implementation task",()=>exportTask(fn),"primary"));
  }
  function candidates() {
    const f=fns.get(selected);
    if(!f?.simple) return [];
    return graph.functions.filter(n=>n.simple && n.module===f.module && n.id!==f.id && n.output===f.inputs[port-1]);
  }
  function apiView() {
    if(!selected || !fns.has(selected)) return {nodes:[],edges:[]};
    const match=candidates();
    return {
      nodes:[...match, fns.get(selected)].map(f=>({id:f.id,kind:"api",function:f.id,label:short(f.id),
                                                   inputs:f.inputs,output:f.output,location:f.location})),
      edges:match.map(f=>({source:f.id,target:selected,port,type:f.output}))
    };
  }
  function selectEdge(e,g) {
    if(mode==="api") return;
    edge=e;which=g;focus=e.target;selected=dict(g.nodes).get(focus)?.function;
    draw(false);
  }
  const W=163, gap=57, header=35, argH=27;
  const nodeW=n=>n.kind==="input"||n.kind==="result"?108:W;
  const nodeH=n=>69+argH*(n.inputs?.length||0);
  // Longest path over the two revisions gives identical coordinates for shared
  // call sites. A cycle in their union falls back to deterministic extra ranks.
  function layout(views) {
    const points=new Map(), incoming=new Map(), rank=new Map(), pending=new Set();
    for(const view of views) for(const n of view.nodes) {
      pending.add(n.id);
      if(!points.has(n.id)||nodeH(n)>nodeH(points.get(n.id))) points.set(n.id,n);
      incoming.set(n.id,[]);
    }
    for(const view of views) for(const e of view.edges) incoming.get(e.target).push(e.source);
    let depth=0;
    while(pending.size) {
      const ready=[...pending].filter(id=>incoming.get(id).every(s=>rank.has(s)));
      if(!ready.length) ready.push(pending.values().next().value);
      ready.forEach(id=>{rank.set(id,depth);pending.delete(id)});
      depth++;
    }
    const groups=Array.from({length:depth},()=>[]);
    for(const [id,r] of rank) groups[r].push(points.get(id));
    if(stage.clientWidth<580 && mode==="flow" && depth>=3) {
      const pos=new Map(), total=group=>group.reduce((s,n)=>s+nodeW(n)+20,-20);
      const w=Math.max(...groups.map(total))+38;
      let y=28;
      for(const group of groups) {
        let x=(w-total(group))/2;
        for(const n of group) {
          pos.set(n.id,{x,y}); x+=nodeW(n)+20;
        }
        y+=Math.max(...group.map(nodeH))+44;
      }
      return {w,h:y-16,pos,vertical:true};
    }
    const rows=groups.map(group=>group.reduce((s,n)=>s+nodeH(n)+42,-42));
    const h=Math.max(186,...rows)+156;
    const pos=new Map();
    let left=24;
    groups.forEach((group,k)=>{
      group.sort((a,b)=>(a.location.line-b.location.line)||(a.position-b.position)||a.id.localeCompare(b.id));
      let top=(h-rows[k])/2;
      for(const n of group) {
        pos.set(n.id,{x:left,y:top});
        top+=nodeH(n)+42;
      }
      left+=Math.max(...group.map(nodeW))+gap;
    });
    return {w:Math.max(200,left-gap+24),h,pos};
  }
  function svg(tag,attrs) {
    const x=document.createElementNS("http://www.w3.org/2000/svg",tag);
    for(const [k,v] of Object.entries(attrs))x.setAttribute(k,v);
    return x;
  }
  function paintDeck(data,geom,top,caption) {
    const layer=text("div",undefined,"deck"+(mode==="depth"?" plane":""));
    Object.assign(layer.style,{width:geom.w+"px",height:geom.h+"px",top:top+"px"});
    if(caption)layer.append(text("h3",caption));
    const paper=svg("svg",{width:geom.w,height:geom.h});
    layer.append(paper);
    const byId=dict(data.nodes);
    for(const e of data.edges) {
      const a=geom.pos.get(e.source), b=geom.pos.get(e.target);
      const src=byId.get(e.source);
      const vertical=geom.vertical;
      const x=a.x+(vertical ? 0.5 : 1)*nodeW(src), y=a.y+nodeH(src)-(vertical?0:17);
      const dest=byId.get(e.target);
      const end=vertical?b.x+nodeW(dest)*e.port/((dest.inputs?.length||1)+1):b.x-5;
      const y2=b.y+(vertical?-3:dest.kind==="result"?nodeH(dest)-17:header+(e.port-.5)*argH);
      const mid=(x+end)/2;
      let d="M"+x+" "+y;
      if(vertical && y2-y>120) {
        const side=x<geom.w/2?10:geom.w-10;
        d+=" C"+x+" "+(y+36)+" "+side+" "+y+" "+side+" "+(y+38)+
           " V"+(y2-39)+" C"+side+" "+(y2-8)+" "+end+" "+(y2-34)+" "+end+" "+y2;
      } else if(vertical) {
        d+=" C"+x+" "+(y+26)+" "+end+" "+(y2-26)+" "+end+" "+y2;
      } else if(end-x>gap+30 || end<x) {
        const track=41;
        d+=" C"+(x+40)+" "+y+" "+(x+10)+" "+track+" "+(x+47)+" "+track+
           " H"+(end-40)+" C"+(end-6)+" "+track+" "+(end-32)+" "+y2+" "+end+" "+y2;
      } else d+=" C"+mid+" "+y+" "+mid+" "+y2+" "+end+" "+y2;
      const active=(e===edge || e.source===focus || e.target===focus) && data===which;
      const cls=mode==="api"?"candidate":changed.has(edgeKey(e))?(data===graph?"changed":"original"):active?"active":"";
      const hit=svg("path",{d,class:"hit"});
      hit.onclick=()=>selectEdge(e,data);
      paper.append(hit,svg("path",{d,class:"wire "+cls}));
      const color=({changed:"#b04b1f",original:"#007769",active:"#255cca",candidate:"#255cca"})[cls]||"#648baf";
      paper.append(svg("path",{d:"M"+end+" "+y2+(vertical?"l-4 -8h8z":"l-8 -4v8z"),fill:color}));
    }
    for(const n of data.nodes) {
      const {x,y}=geom.pos.get(n.id);
      const name=n.function?short(n.function):n.label;
      const b=button("",()=>{
        edge=null;
        if(mode==="api") {selected=n.function;port=1;draw(true);return;}
        focus=n.id;selected=n.function;which=data;draw(false);
      },"node");
      b.dataset.kind=n.kind;b.dataset.id=n.id;
      b.title=(n.function||n.label)+" · "+(n.output||"?");
      b.setAttribute("aria-pressed",String(mode==="api"?selected===n.id:focus===n.id && data===which));
      Object.assign(b.style,{left:x+"px",top:y+"px",width:nodeW(n)+"px",height:nodeH(n)+"px"});
      const title=text("span","","name");
      title.append(text("b",n.kind==="unknown"?"?":n.function?"ƒ":n.kind==="result"?"↳":"↦"),text("span",name,"short"));
      b.append(title);
      (n.inputs||[]).forEach((t,i)=>{
        const line=text("span","","arg");
        line.append(text("small","#"+(i+1)),text("span",compact(t),"short"));
        b.append(line);
      });
      const out=text("span","","out");
      out.append(text("span",n.function && name!==n.label?n.label:"","short"),text("span",compact(n.output),"short"));
      b.append(out);
      layer.append(b);
    }
    world.append(layer);
    return layer;
  }
  function position() {
    world.style.transform="translate("+tx+"px,"+ty+"px) scale("+scale+")";
  }
  function fit() {
    scale=Math.max(.08,Math.min(1.22,(stage.clientWidth-20)/width,(stage.clientHeight-85)/height));
    tx=(stage.clientWidth-width*scale)/2;ty=(stage.clientHeight-height*scale)/2-7;
    position();
  }
  function zoom(factor) {
    const next=Math.max(.06,Math.min(3,scale*factor));
    tx=stage.clientWidth/2-(stage.clientWidth/2-tx)*next/scale;
    ty=stage.clientHeight/2-(stage.clientHeight/2-ty)*next/scale;
    scale=next;position();
  }
  function draw(reset) {
    const active=document.activeElement?.dataset;
    const restore=active?.id, old=document.activeElement?.closest(".deck")?.dataset.version;
    world.replaceChildren();
    const depth=mode==="depth";
    $("#angle").hidden=!depth;
    document.querySelectorAll("[data-mode]").forEach(b=>{
      b.setAttribute("aria-pressed",String(b.dataset.mode===mode));
      b.disabled=b.dataset.mode!=="api"&&!nodes.size;
    });
    document.querySelectorAll("[data-function]").forEach(b=>b.setAttribute("aria-pressed",String(b.dataset.function===selected)));
    const views=mode==="api"?[apiView()]:depth && approved?[graph,approved]:[graph];
    const geom=layout(views);
    stage.classList.toggle("tall",!!geom.vertical);
    world.classList.toggle("vertical",!!geom.vertical);
    const legend=$("#legend");
    legend.replaceChildren(text("i","",mode==="api"?"dash":""),document.createTextNode(mode==="api"?"Matching candidates":"Argument dependencies"));
    if(changed.size && mode!=="api")legend.append(text("i","","delta"),document.createTextNode("Source changed"));
    const tilt=Number($("#yaw").value), angle=tilt*Math.PI/180;
    const span=geom.h*Math.cos(angle)+geom.w*Math.abs(Math.sin(angle));
    width=depth?geom.w*Math.cos(angle)+geom.h*Math.abs(Math.sin(angle)):geom.w;
    const step=depth?span*.79+21:geom.h;
    height=step*views.length;
    views.forEach((v,i)=>{
      const layer=paintDeck(v,geom,i*step,depth?(i?"Baseline":"Review"):"");
      layer.dataset.version=String(i);
      if(depth) {
        layer.style.transformOrigin="center";
        layer.style.left=(width-geom.w)/2+"px";
        layer.style.top=(i*step+(step-geom.h)/2)+"px";
        layer.style.transform="perspective("+Math.max(2800,width*5)+"px) rotateX(38deg) rotateZ("+tilt+"deg)";
      }
    });
    if(reset)fit();
    inspect();
    if(restore) [...world.querySelectorAll(".node")].find(b=>b.dataset.id===restore&&
       b.closest(".deck").dataset.version===old)?.focus({preventScroll:true});
  }
  document.querySelectorAll("[data-mode]").forEach(b=>b.onclick=()=>{
    mode=b.dataset.mode;edge=null;which=graph;port=1;
    if(mode==="api")selected=fns.has(selected)?selected:graph.functions[0]?.id;
    else {
      focus=graph.nodes.find(n=>n.function===selected)?.id||graph.nodes.find(n=>n.id.endsWith("/return"))?.id||graph.nodes[0]?.id;
      selected=nodes.get(focus)?.function;
    }
    draw(true);
  });
  $("#less").onclick=()=>zoom(.82);$("#more").onclick=()=>zoom(1.22);
  $("#fit").onclick=fit;
  $("#yaw").oninput=()=>draw(true);
  let drag=null;
  stage.onpointerdown=e=>{
    if(e.target.closest("button,input,label,.hit")) return;
    drag=[e.clientX-tx,e.clientY-ty];stage.setPointerCapture(e.pointerId);stage.classList.add("dragging");
  };
  stage.onpointermove=e=>{
    if(drag) {tx=e.clientX-drag[0];ty=e.clientY-drag[1];position();}
  };
  stage.onpointerup=stage.onpointercancel=()=>{drag=null;stage.classList.remove("dragging")};
  draw(true);
  let priorWidth=stage.clientWidth;
  new ResizeObserver(()=>{
    if(priorWidth!==stage.clientWidth){priorWidth=stage.clientWidth;draw(true)}
    else fit();
  }).observe(stage);
})();
