const NS = "http://www.w3.org/2000/svg";
export const CITY = "#3573ad", SELECTED = "#cf593f";
const fmt = (n) => Number(n).toLocaleString("ko-KR", { maximumFractionDigits: 0 });
function el(tag, attrs = {}, text) {
  const node = document.createElementNS(NS, tag);
  for (const [key, value] of Object.entries(attrs)) node.setAttribute(key, value);
  if (text !== undefined) node.textContent = text;
  return node;
}
function extent(values) {
  let lo = Infinity, hi = -Infinity;
  for (const v of values) if (Number.isFinite(v)) { lo = Math.min(lo, v); hi = Math.max(hi, v); }
  if (!Number.isFinite(lo)) return [0, 1];
  if (lo === hi) return [lo - .5, hi + .5];
  const pad = (hi - lo) * .07;
  return [lo - pad, hi + pad];
}
function frame(container, xr, yr, { xlabel, ylabel, xformat = fmt, yformat = fmt, zero = false } = {}) {
  container.replaceChildren();
  const w = Math.max(300, container.clientWidth), h = Math.max(220, container.clientHeight);
  const p = { l: 55, r: 18, t: 34, b: 47 };
  const svg = el("svg", { viewBox: `0 0 ${w} ${h}`, role: "img", "aria-label": container.getAttribute("aria-label") || xlabel });
  container.append(svg);
  const x = v => p.l + (v - xr[0]) / (xr[1] - xr[0]) * (w - p.l - p.r);
  const y = v => h - p.b - (v - yr[0]) / (yr[1] - yr[0]) * (h - p.t - p.b);
  for (let i = 0; i <= 4; i++) {
    const xx = xr[0] + (xr[1] - xr[0]) * i / 4, yy = yr[0] + (yr[1] - yr[0]) * i / 4;
    svg.append(el("line", { x1: x(xx), x2: x(xx), y1: p.t, y2: h - p.b, class: "gridline" }),
      el("line", { x1: p.l, x2: w - p.r, y1: y(yy), y2: y(yy), class: "gridline" }),
      el("text", { x: x(xx), y: h - p.b + 20, "text-anchor": "middle", class: "tick" }, xformat(xx)),
      el("text", { x: p.l - 8, y: y(yy) + 4, "text-anchor": "end", class: "tick" }, yformat(yy)));
  }
  if (zero) {
    if (xr[0] < 0 && xr[1] > 0) svg.append(el("line", { x1:x(0),x2:x(0),y1:p.t,y2:h-p.b,class:"zero" }));
    if (yr[0] < 0 && yr[1] > 0) svg.append(el("line", { x1:p.l,x2:w-p.r,y1:y(0),y2:y(0),class:"zero" }));
  }
  svg.append(el("text", { x: (p.l + w - p.r) / 2, y: h - 6, "text-anchor": "middle", class: "axis-label" }, xlabel),
    el("text", { transform: `translate(14 ${(p.t + h - p.b) / 2}) rotate(-90)`, "text-anchor": "middle", class: "axis-label" }, ylabel));
  return { svg, x, y, w, h, p };
}
function path(svg, points, x, y, color, dashed = false, width = 1.8) {
  if (!points.length) return;
  const d = points.map((p, i) => `${i ? "L" : "M"}${x(p.x).toFixed(2)},${y(p.y).toFixed(2)}`).join(" ");
  svg.append(el("path", { d, fill: "none", stroke: color, "stroke-width": width, ...(dashed ? { "stroke-dasharray": "7 5" } : {}) }));
}
export function message(container, text) {
  const p = document.createElement("p"); p.className = "chart-message"; p.textContent = text;
  container.replaceChildren(p);
}
export function renderDensity(container, series) {
  const valid = series.filter(s => s.data?.points?.length);
  if (!valid.length) return message(container, "가격 분포를 보려면 서로 다른 가격의 거래가 2건 이상 필요합니다.");
  const xs = valid.flatMap(s => s.data.points.map(p => p.x));
  const ys = valid.flatMap(s => s.data.points.map(p => p.y));
  const xr = [Math.max(0, Math.min(...xs)), Math.max(...xs)], yr = [0, Math.max(...ys) * 1.12];
  const c = frame(container, xr, yr, { xlabel: "평당가격 (만원/평)", ylabel: "분포 밀도", yformat: n => n.toFixed(4) });
  valid.forEach((s, i) => {
    path(c.svg, s.data.points.map(p=>({x:p.x,y:p.y})), c.x, c.y, s.color, false, 2);
    c.svg.append(el("line", { x1:c.x(s.data.mean),x2:c.x(s.data.mean),y1:c.p.t,y2:c.h-c.p.b,stroke:s.color,"stroke-dasharray":"6 5","stroke-width":1.2 }),
      el("text", { x:c.w-c.p.r,y:14+i*17,fill:s.color,"text-anchor":"end" }, `${s.label} 평균 ${fmt(s.data.mean)}만원`));
  });
}
export function renderTrend(container, series) {
  const valid = series.filter(s => s.points.length);
  if (!valid.length) return message(container, "선택한 조건에 거래가 없습니다.");
  const day = str => Date.parse(str + "T00:00:00Z");
  const all = valid.flatMap(s => [...s.points, ...s.fit]);
  const xr = extent(all.map(p=>day(p.month))), yr = extent(all.map(p=>p.price));
  const c = frame(container, xr, yr, { xlabel: "거래 월", ylabel: "평당가격 (만원/평)", xformat: n=>{const d=new Date(n);return `${String(d.getUTCFullYear()).slice(2)}.${String(d.getUTCMonth()+1).padStart(2,"0")}`;} });
  valid.forEach(s => {
    path(c.svg, s.points.map(p=>({x:day(p.month),y:p.price})),c.x,c.y,s.color,false,s.baseline?1.5:1.8);
    path(c.svg, s.fit.map(p=>({x:day(p.month),y:p.price})),c.x,c.y,s.color,true,2);
    if (!s.baseline) s.points.forEach(p => {
      const dot = el("circle", { cx:c.x(day(p.month)),cy:c.y(p.price),r:2.4,fill:s.color });
      dot.append(el("title",{},`${s.label} · ${p.month.slice(0,7)} · ${fmt(p.price)}만원/평 · ${p.n}건`)); c.svg.append(dot);
    });
  });
}
const featureNames = { con_year:"건축연도", floor:"평균 층수", py:"평당가격", area:"전용면적", new:"건축연도", price:"거래금액" };
export function renderPca(container, pca, { focused, query = "", enlarged = false, inspect = () => {} } = {}) {
  if (!focused) return message(container, "지도에서 관심 지역이나 여러 아파트를 고르면\n단지별 특성을 비교할 수 있습니다.");
  if (!pca) return message(container, "특성 차이가 있는 아파트 3개 이상을 골라 주세요.\n선택한 기간에 거래가 있어야 합니다.");
  const points = pca.points, loadings = pca.loadings;
  const xr = extent([...points.map(p=>p.PC1), ...loadings.map(p=>p.x), 0]), yr = extent([...points.map(p=>p.PC2), ...loadings.map(p=>p.y), 0]);
  const c = frame(container, xr, yr, { xlabel:`PC1 (${(pca.variance[0]*100).toFixed(1)}%)`,ylabel:`PC2 (${(pca.variance[1]*100).toFixed(1)}%)`,xformat:n=>n.toFixed(1),yformat:n=>n.toFixed(1),zero:true });
  const q = query.trim().toLocaleLowerCase("ko-KR");
  const matches = points.filter(p=>`${p.name} ${p.id}`.toLocaleLowerCase("ko-KR").includes(q));
  const boxes = [], labelLayer = el("g", { "pointer-events": "none" });
  const label = (name, xx, yy, feature = false) => {
    const width = Math.min(c.w-c.p.l-c.p.r, Math.max(45, [...name].reduce((v,ch)=>v+(/[\uac00-\ud7af]/.test(ch)?12:6.5),0)+12)), height = 23;
    const choices = [[10,-30],[10,8],[-width-10,-30],[-width-10,8],[-width/2,-42],[-width/2,22]];
    for (const [dx,dy] of choices) {
      const left=Math.max(c.p.l,Math.min(c.w-c.p.r-width,xx+dx)),top=Math.max(c.p.t,Math.min(c.h-c.p.b-height,yy+dy));
      const b={x:left,y:top,w:width,h:height};
      if (boxes.some(a=>b.x<a.x+a.w+3&&b.x+b.w+3>a.x&&b.y<a.y+a.h+3&&b.y+b.h+3>a.y)) continue;
      boxes.push(b);
      let displayName=name;
      const textWidth=s=>[...s].reduce((v,ch)=>v+(/[\uac00-\ud7af]/.test(ch)?12:6.5),0);
      if(textWidth(displayName)>width-12){
        while(textWidth(displayName+"…")>width-12&&displayName.length>2)displayName=displayName.slice(0,-1);
        displayName+="…";
      }
      labelLayer.append(el("line",{x1:xx,y1:yy,x2:left+width/2,y2:top+height/2,stroke:feature?"#a8bccb":"#d0d9e0","stroke-width":.8}),
        el("rect",{x:left,y:top,width,height,rx:3,fill:feature?"#edf4fa":"#fff",stroke:feature?"#adc4d7":"#d2dce4"}),
        el("text",{x:left+width/2,y:top+16,"text-anchor":"middle",fill:feature?"#365e7e":"#465b6a"},displayName));
      return;
    }
  };
  loadings.forEach(l => {
    const xx=c.x(l.x),yy=c.y(l.y),ox=c.x(0),oy=c.y(0),angle=Math.atan2(yy-oy,xx-ox);
    c.svg.append(el("line",{x1:ox,y1:oy,x2:xx,y2:yy,stroke:"#8eabbf","stroke-width":1.5}),el("path",{d:`M${xx-7*Math.cos(angle-.4)},${yy-7*Math.sin(angle-.4)} L${xx},${yy} L${xx-7*Math.cos(angle+.4)},${yy-7*Math.sin(angle+.4)}`,fill:"none",stroke:"#8eabbf","stroke-width":1.5}));
    label(featureNames[l.feature]||l.feature,xx,yy,true);
  });
  points.forEach(p => {
    const hit = !q || matches.includes(p), dot=el("circle",{cx:c.x(p.PC1),cy:c.y(p.PC2),r:q&&hit?6:4.2,fill:q&&hit?CITY:SELECTED,opacity:hit?.85:.2,tabindex:0,role:"button","aria-label":p.name,style:"cursor:pointer"});
    dot.append(el("title",{},p.name));
    for (const event of ["pointerenter","focus","click"]) dot.addEventListener(event,()=>inspect(p.name));
    dot.addEventListener("keydown",e=>{if(e.key==="Enter"||e.key===" "){e.preventDefault();inspect(p.name);}});
    c.svg.append(dot);
  });
  const named = q ? matches.slice(0,24) : points.length <= (enlarged?24:12) ? points : [];
  named.forEach(p=>label(p.name,c.x(p.PC1),c.y(p.PC2)));
  c.svg.append(labelLayer);
  return { count: points.length, matches: matches.length };
}
