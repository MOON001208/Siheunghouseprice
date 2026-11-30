import { renderDensity, renderTrend, renderPca, message, CITY, SELECTED } from "./plots.mjs";
const $ = id => document.getElementById(id);
const nfmt = n => Number(n).toLocaleString("ko-KR", { maximumFractionDigits: 0 });
const pricefmt = n => Number(n).toLocaleString("ko-KR", { maximumFractionDigits: 1 });
const text = (tag, content, cls) => { const e=document.createElement(tag); if(content!==undefined)e.textContent=content; if(cls)e.className=cls; return e; };
const palette=["#d55e00","#0072b2","#009e73","#7b45a0","#b85f90","#8b6508","#148b9b","#555555"];
let data, manifest, worker, result, map, boundary, cityBounds, cluster, sequence=0, currentChart="pca";
let tablePage=0, tableRows=[], tableSort="date", sortDirection=-1, resizeTimer;
const state={area:[],built:[],dates:[],dong:"",apartmentIds:[],gridIds:[],mode:"grid"};
const apartments=new Map(), markers=new Map(), gridLayers=new Map(), colorRegistry=new Map();
function aptLabel(a){return `${a.dong} ${a.name} (${a.jibun})`;}
function color(id){if(!colorRegistry.has(id)){const i=colorRegistry.size;colorRegistry.set(id,palette[i]||`hsl(${i*137.508%360} 52% 42%)`);}return colorRegistry.get(id);}
function filters(){return {area:state.area,built:state.built,dates:state.dates,dong:state.dong,apartmentIds:state.apartmentIds,gridIds:state.gridIds};}
function request(){if(!worker)return;sequence++; $("charts").setAttribute("aria-busy","true"); worker.postMessage({id:sequence,filters:filters()});}
function selectionChanged(){tablePage=0;request();renderSelected();}
function clearSelection(){state.apartmentIds=[];state.gridIds=[];selectionChanged();}
function toggleApartment(id){
  if(!apartments.has(id))return;
  const first=!state.apartmentIds.length;
  state.gridIds=[];
  state.apartmentIds=state.apartmentIds.includes(id)?state.apartmentIds.filter(x=>x!==id):[...state.apartmentIds,id];
  state.apartmentIds.forEach(color);
  if(first&&state.apartmentIds.length)$("trend-mode").value="apartments";
  if(!state.apartmentIds.length)$("trend-mode").value="scope";
  selectionChanged();
}
function defaultFilters(){state.area=[manifest.areaMin,manifest.areaMax];state.built=[manifest.builtMin,manifest.builtMax];state.dates=[manifest.dateMin,manifest.dateMax];state.dong="";state.apartmentIds=[];state.gridIds=[];state.mode="grid";}
function controlsFromState(){
  for(const key of ["area","built"]){
    ["min","max"].forEach((bound,i)=>{const e=$(`${key}-${bound}`);e.min=manifest[`${key}Min`];e.max=manifest[`${key}Max`];e.step=1;e.value=state[key][i];});
    $(`${key}-values`).textContent=`${state[key][0]} ~ ${state[key][1]}`;
  }
  $("date-min").value=state.dates[0];$("date-max").value=state.dates[1];$("date-error").hidden=true;$("dong").value=state.dong;
  document.querySelector(`input[name=mode][value=${state.mode}]`).checked=true;
  $("apartment-picker").hidden=state.mode!=="apartments";
}
function initializeMap(city){
  map=L.map("map",{scrollWheelZoom:true,preferCanvas:false});
  for(const [name,z]of[["grids",410],["city",430],["selection",450],["apartments",460]])map.createPane(name).style.zIndex=z;
  L.tileLayer("https://{s}.tile.openstreetmap.org/{z}/{x}/{y}.png",{maxZoom:19,attribution:'&copy; <a href="https://www.openstreetmap.org/copyright">OpenStreetMap</a> contributors | 경계: <a href="https://sgis.kostat.go.kr/">SGIS</a> · <a href="https://github.com/vuski/admdongkor">vuski</a> (<a href="https://creativecommons.org/licenses/by/4.0/">CC BY 4.0</a>)'}).addTo(map);
  boundary=L.layerGroup([L.geoJSON(city,{pane:"city",interactive:false,style:{color:"white",weight:7,fill:false,opacity:.9}}),L.geoJSON(city,{pane:"city",interactive:false,style:{color:"#6650a4",weight:3,fill:false,opacity:1}})]).addTo(map);
  cityBounds=L.geoJSON(city).getBounds(); map.fitBounds(cityBounds,{padding:[12,12]});
  L.control.layers(null,{"시흥시 경계":boundary},{collapsed:true}).addTo(map);
  const key=L.control({position:"bottomleft"});key.onAdd=()=>{const e=text("div","━ 시흥시 경계 · 2026.10","city-boundary-key");return e;};key.addTo(map);
  for(const grid of data.grids){
    const polygon=L.polygon(grid.ring.map(([lon,lat])=>[lat,lon]),{pane:"grids",color:"#677f91",weight:.7,fillColor:"#8ca6b9",fillOpacity:.07,bubblingMouseEvents:false}).addTo(map);
    polygon.on("click",e=>{
      if(state.mode!=="grid")return; if(e.originalEvent)L.DomEvent.stop(e.originalEvent);
      state.apartmentIds=[];$("trend-mode").value="scope";
      state.gridIds=state.gridIds.includes(grid.id)?state.gridIds.filter(x=>x!==grid.id):[...state.gridIds,grid.id];selectionChanged();
    });gridLayers.set(grid.id,polygon);
  }
  cluster=L.markerClusterGroup({clusterPane:"apartments",showCoverageOnHover:false,spiderfyOnMaxZoom:true,maxClusterRadius:32,animate:false});
  for(const a of data.apartments){
    const marker=L.marker([a.lat,a.lon],{pane:"apartments",bubblingMouseEvents:false,title:aptLabel(a),alt:aptLabel(a),apartmentId:a.id,icon:markerIcon(false)});
    marker.on("click",e=>{if(e.originalEvent)L.DomEvent.stop(e.originalEvent);toggleApartment(a.id);});markers.set(a.id,marker);
  }
}
function markerIcon(chosen){return L.divIcon({className:`apt-dot${chosen?" chosen":""}`,iconSize:[chosen?14:12,chosen?14:12],iconAnchor:[chosen?7:6,chosen?7:6]});}
function updateMap(){
  const scope=new Set(data.apartments.filter(a=>state.dong&&a.dong===state.dong&&result.apartmentCounts[a.id]).map(a=>a.gridId));
  for(const [id,polygon]of gridLayers){const chosen=state.gridIds.includes(id);polygon.setStyle({pane:chosen?"selection":"grids",color:chosen?"#ee7b21":scope.has(id)?"#3573ad":"#677f91",weight:chosen?3:scope.has(id)?2:.7,dashArray:!chosen&&scope.has(id)?"5 4":null,fillColor:chosen?"#ffba6b":"#8ca6b9",fillOpacity:chosen?.45:.07});if(chosen)polygon.bringToFront();}
  if(state.mode==="apartments"){
    if(!map.hasLayer(cluster))map.addLayer(cluster);
    const add=[],remove=[];
    for(const [id,marker]of markers){
      const count=result.apartmentCounts[id]||0,visible=Boolean(count),onMap=cluster.hasLayer(marker);
      if(visible&&!onMap)add.push(marker);if(!visible&&onMap)remove.push(marker);
      const chosen=state.apartmentIds.includes(id);
      if(marker.options.chosen!==chosen){marker.setIcon(markerIcon(chosen));marker.options.chosen=chosen;}
      const a=apartments.get(id),hint=`${aptLabel(a)} · ${nfmt(count)}건${a.source==="kakao_historical_parcel"?" · 과거 단지 지번 위치":""}`;
      if(marker.options.hint!==hint){marker.unbindTooltip();marker.bindTooltip(text("span",hint));marker.options.hint=hint;}
    }
    if(remove.length)cluster.removeLayers(remove);if(add.length)cluster.addLayers(add);
  }else if(map.hasLayer(cluster))map.removeLayer(cluster);
  $("apartment-picker").hidden=state.mode!=="apartments";
  $("map-hint").textContent=state.mode==="apartments"?"아파트 점을 눌러 여러 단지를 함께 고르세요. 다시 누르면 해제됩니다. 숫자가 있는 묶음은 누르면 펼쳐집니다.":"지도 격자를 클릭해 여러 지역을 함께 고르세요. 다시 누르면 해제됩니다. 휠로 확대·축소할 수 있습니다.";
}
function renderSelected(){
  $("selected-apartments").replaceChildren(...state.apartmentIds.map(id=>{
    const a=apartments.get(id),b=text("button",`${aptLabel(a)} ×`);b.type="button";b.setAttribute("aria-label",`${aptLabel(a)} 선택 해제`);b.addEventListener("click",()=>toggleApartment(id));return b;
  }));
}
function showApartmentOptions(){
  if(!result)return;
  const q=$("apartment-search").value.trim().toLocaleLowerCase("ko-KR");
  const options=data.apartments.filter(a=>result.apartmentCounts[a.id]&&`${aptLabel(a)}`.toLocaleLowerCase("ko-KR").includes(q)).sort((a,b)=>aptLabel(a).localeCompare(aptLabel(b),"ko")).slice(0,50);
  const box=$("apartment-options");box.hidden=false;
  box.replaceChildren(...options.map(a=>{const chosen=state.apartmentIds.includes(a.id),b=text("button",`${chosen?"✓ ":""}${aptLabel(a)} · ${nfmt(result.apartmentCounts[a.id])}건`);b.type="button";b.setAttribute("aria-pressed",String(chosen));b.addEventListener("click",()=>{toggleApartment(a.id);box.hidden=true;$("apartment-search").value="";$("apartment-search").focus();});return b;}));
  if(!options.length)box.append(text("p","해당 조건에 거래가 있는 아파트가 없습니다.","helper"));
}
function scopeLabel(){if(state.apartmentIds.length)return `아파트 ${state.apartmentIds.length}개 선택`;if(state.gridIds.length)return `${state.gridIds.length}개 격자 선택`;return state.dong||"시흥시 전체";}
function renderSummary(){const s=result.summary;$("summary").textContent=s.count?`${scopeLabel()} · 거래 ${nfmt(s.count)}건 · 아파트 ${s.apartments}개 · 평균 평당가격 ${nfmt(s.mean)}만원`:`${scopeLabel()} · 조건에 해당하는 거래가 없습니다. 필터 또는 선택을 조정해 주세요.`;}
function trends(){
  if($("trend-mode").value==="apartments"){
    if(!state.apartmentIds.length)return [];
    return [{label:"시흥시 전체",color:"#a9b0b6",points:result.base.monthly,fit:[],baseline:true},...result.apartmentSeries.map(s=>({...s,label:aptLabel(apartments.get(s.id)),color:color(s.id)}))];
  }
  return [{label:"시흥시 전체",color:CITY,points:result.base.monthly,fit:result.base.fit},...(result.focused?[{label:"선택 지역",color:SELECTED,points:result.focus.monthly,fit:result.focus.fit}]:[])];
}
function renderLegend(target){
  target.replaceChildren();
  if($("trend-mode").value!=="apartments")return;
  for(const s of trends()){
    const item=text("span",undefined,"legend-item"),swatch=text("i",undefined,"swatch");swatch.style.background=s.color;item.append(swatch,document.createTextNode(s.label+(s.points.length?"":" · 해당 기간 거래 없음")));target.append(item);
  }
}
function plot(kind,container,enlarged=false){
  if(!result)return;
  if(kind==="density")renderDensity(container,[{label:"전체",color:CITY,data:result.base.density},...(result.focused?[{label:"선택",color:SELECTED,data:result.focus.density}]:[])]);
  if(kind==="trend"){
    if($("trend-mode").value==="apartments"&&!state.apartmentIds.length)message(container,"지도에서 여러 아파트를 고르면\n단지별 가격 추이를 비교할 수 있습니다.");else renderTrend(container,trends());
  }
  if(kind==="pca"){
    const query=enlarged?$("pca-search").value:"",target=enlarged?$("detail-inspect"):$("pca-inspect");
    const info=renderPca(container,result.pca,{focused:result.focused,query,enlarged,inspect:name=>{target.textContent=`아파트: ${name}`;}});
    target.textContent=info?(query?info.matches?`${info.matches}개 단지 일치 · 점을 가리키거나 터치해 이름 확인` :"일치하는 아파트가 없습니다.":`${info.count}개 단지 · 점을 가리키거나 터치해 이름 확인${info.count>12?" · 크게 보기에서 이름 검색":""}`):"PCA는 특성 차이가 있는 아파트 3개 이상을 골라 주세요.";
  }
}
function renderCharts(){
  for(const kind of["density","trend","pca"])plot(kind,$(`${kind}-chart`));
  renderLegend($("trend-legend"));
  $("trend-note").textContent=$("trend-mode").value==="apartments"?"단지별 실선·점은 월평균, 점선은 선형 회귀선입니다. 회색은 시흥시 전체입니다.":"실선·점은 월평균, 점선은 선택 기간의 월평균에 맞춘 선형 회귀선입니다.";
  if($("chart-dialog").open)renderDetail();
}
function renderDetail(){plot(currentChart,$("detail-chart"),true);$("detail-legend").replaceChildren();if(currentChart==="trend")renderLegend($("detail-legend"));if(currentChart!=="pca")$("detail-inspect").textContent=currentChart==="trend"?$("trend-note").textContent:"점선은 평균 가격입니다. 오른쪽에 있을수록 평당가격이 높습니다.";}
function showChart(kind){currentChart=kind;$("dialog-title").textContent={density:"가격 분포",trend:"월별 가격 흐름",pca:"아파트 특성 비교 · PCA"}[kind];$("pca-search-label").hidden=kind!=="pca";$("pca-search").value="";$("chart-dialog").showModal();renderDetail();}
function rebuildTable(){
  const q=$("table-search").value.trim().toLocaleLowerCase("ko-KR");
  tableRows=result.selected.filter(i=>{if(!q)return true;const row=data.rows[i],a=data.apartments[row[0]];return `${row[1]} ${aptLabel(a)} ${row[4]}`.toLocaleLowerCase("ko-KR").includes(q);});
  const column={date:1,area:2,price:4,py:5}[tableSort];
  tableRows.sort((i,j)=>{const a=data.rows[i][column],b=data.rows[j][column];return(a<b?-1:a>b?1:i-j)*sortDirection;});
  tablePage=Math.max(0,Math.min(tablePage,Math.ceil(tableRows.length/20)-1));renderTable();
}
function tableValues(i,formatted=true){const r=data.rows[i],a=data.apartments[r[0]];return[r[1],a.dong,a.jibun,a.name,r[6],r[2],r[3],formatted?nfmt(r[4]):r[4],formatted?pricefmt(r[5]):r[5]];}
function renderTable(){
  $("table-body").replaceChildren(...tableRows.slice(tablePage*20,tablePage*20+20).map(i=>{const tr=document.createElement("tr");for(const v of tableValues(i))tr.append(text("td",v));return tr;}));
  if(!tableRows.length){const tr=document.createElement("tr"),td=text("td","조건에 해당하는 거래가 없습니다.");td.colSpan=9;tr.append(td);$("table-body").append(tr);}
  $("table-count").textContent=tableRows.length?`전체 ${nfmt(tableRows.length)}건 중 ${nfmt(tablePage*20+1)}~${nfmt(Math.min(tableRows.length,tablePage*20+20))}건 표시`:"표시할 거래가 없습니다.";
  $("page-prev").disabled=tablePage===0;$("page-next").disabled=(tablePage+1)*20>=tableRows.length;
}
function download(){
  const quote=v=>`"${String(v).replaceAll('"','""')}"`;
  const header=["거래일","동네","지번","아파트","건축연도","전용면적(㎡)","층","거래금액(만원)","평당가격(만원/평)"];
  const csv="\ufeff"+[header,...tableRows.map(i=>tableValues(i,false))].map(row=>row.map(quote).join(",")).join("\r\n")+"\r\n";
  const url=URL.createObjectURL(new Blob([csv],{type:"text/csv;charset=utf-8"})),a=document.createElement("a");a.href=url;a.download=`siheung-transactions-${new Date().toISOString().slice(0,10)}.csv`;a.click();setTimeout(()=>URL.revokeObjectURL(url),10000);
}
function sourceInfo(){
  const content=$("source-content"),dl=document.createElement("dl");
  for(const[k,v]of[["지도 연결 거래",`${nfmt(manifest.rows)}건`],["표시 단지",`${manifest.apartments}개`],["500m 격자",`${manifest.grids}개`],["API 취소 제외 입력",`${nfmt(manifest.sourceRows)}건`],["좌표 미해결로 제외",`${manifest.missingCoordinates}건`],["마지막 자료 생성",new Date(manifest.updatedAt).toLocaleString("ko-KR")]])dl.append(text("dt",k),text("dd",v));
  content.replaceChildren(dl,text("p","국토교통부 아파트 매매 실거래가 상세 API의 신고 자료입니다. 취소·해제 표시가 있는 거래를 제외하고, 고유 거래번호가 없어 동일한 원본 행은 임의로 삭제하지 않았습니다."),text("p",`카카오 주소 확인과 개별 공간 검토로 누락된 좌표를 복구했습니다. 영남1은 과거 단지 지번 위치로 표시합니다.${manifest.missingCoordinates?` 철거된 과거 단지의 거래 ${nfmt(manifest.missingCoordinates)}건은 정확한 옛 위치를 확인할 수 없어 제외했습니다.`:""}`),text("p","거래 기록이 없는 신축은 이 자료에 나타나지 않습니다. 표시하는 경계는 2026.10 SGIS 기반 vuski 가공 자료이며 법적 측량 경계가 아닙니다."));
  const a=text("a","경계 출처와 라이선스");a.href="data/BOUNDARY_SOURCE.md";content.append(a);
}
function fitDong(){const ap=data.apartments.filter(a=>!state.dong||a.dong===state.dong);if(state.dong&&ap.length)map.fitBounds(L.latLngBounds(ap.map(a=>[a.lat,a.lon])),{padding:[30,30],maxZoom:14});else map.fitBounds(cityBounds,{padding:[12,12]});}
function wireControls(){
  for(const key of["area","built"])for(const[bound,index]of[["min",0],["max",1]])$(`${key}-${bound}`).addEventListener("input",e=>{
    state[key][index]=Math.max(manifest[`${key}Min`],Math.min(manifest[`${key}Max`],Number(e.target.value)));
    if(state[key][0]>state[key][1])state[key][1-index]=state[key][index];
    controlsFromState();selectionChanged();
  });
  for(const id of["date-min","date-max"])$(id).addEventListener("change",()=>{const from=$("date-min").value,to=$("date-max").value,valid=from&&to&&from<=to;$("date-error").hidden=valid;if(valid){state.dates=[from,to];selectionChanged();}});
  $("dong").addEventListener("change",()=>{state.dong=$("dong").value;state.gridIds=[];state.apartmentIds=state.apartmentIds.filter(id=>!state.dong||apartments.get(id).dong===state.dong);if(!state.apartmentIds.length)$("trend-mode").value="scope";fitDong();selectionChanged();});
  document.querySelectorAll("input[name=mode]").forEach(e=>e.addEventListener("change",()=>{state.mode=e.value;clearSelection();$("trend-mode").value="scope";}));
  $("clear").addEventListener("click",clearSelection);
  $("reset").addEventListener("click",()=>{defaultFilters();controlsFromState();$("trend-mode").value="scope";$("apartment-search").value="";$("table-search").value="";$("apartment-options").hidden=true;fitDong();selectionChanged();});
  $("apartment-search").addEventListener("input",showApartmentOptions);$("apartment-search").addEventListener("focus",showApartmentOptions);
  document.addEventListener("click",e=>{if(!e.target.closest("#apartment-picker"))$("apartment-options").hidden=true;});
  document.addEventListener("keydown",e=>{if(e.key!=="Escape")return;const dialog=document.querySelector("dialog[open]");if(dialog){e.preventDefault();e.stopPropagation();dialog.close();return;}clearSelection();$("apartment-options").hidden=true;},true);
  for(const tab of["chart","table"])$(`${tab}-tab`).addEventListener("click",()=>{const charts=tab==="chart";$("charts").hidden=!charts;$("table-panel").hidden=charts;$("chart-tab").setAttribute("aria-selected",String(charts));$("table-tab").setAttribute("aria-selected",String(!charts));if(charts)renderCharts();else renderTable();});
  $("trend-mode").addEventListener("change",renderCharts);
  document.querySelectorAll(".zoom").forEach(e=>e.addEventListener("click",()=>showChart(e.dataset.chart)));
  $("pca-search").addEventListener("input",renderDetail);
  for(const[type,close]of[["chart-dialog","dialog-close"],["source-dialog","source-close"]]){
    $(close).addEventListener("click",()=>$(type).close());$(type).addEventListener("click",e=>{if(e.target===$(type)){const r=$(type).getBoundingClientRect();if(e.clientX<r.left||e.clientX>r.right||e.clientY<r.top||e.clientY>r.bottom)$(type).close();}});
  }
  $("source-open").addEventListener("click",()=>$("source-dialog").showModal());
  $("table-search").addEventListener("input",()=>{tablePage=0;rebuildTable();});
  document.querySelectorAll("[data-sort]").forEach(e=>e.addEventListener("click",()=>{sortDirection=tableSort===e.dataset.sort?-sortDirection:-1;tableSort=e.dataset.sort;tablePage=0;rebuildTable();}));
  $("page-prev").addEventListener("click",()=>{tablePage--;renderTable();});$("page-next").addEventListener("click",()=>{tablePage++;renderTable();});$("download").addEventListener("click",download);
  window.addEventListener("resize",()=>{clearTimeout(resizeTimer);resizeTimer=setTimeout(()=>{map.invalidateSize();if(!state.dong&&!state.apartmentIds.length&&!state.gridIds.length)map.fitBounds(cityBounds,{padding:[12,12]});if(result)renderCharts();},150);});
}
async function initialize(){
  const response=await fetch("data/manifest.json",{cache:"no-store"});if(!response.ok)throw new Error("Manifest unavailable");manifest=await response.json();
  if(!/^snapshot\.[a-f0-9]{32}\.json$/.test(manifest.file)||manifest.boundaryFile!=="boundary.geojson")throw new Error("Invalid manifest");
  const responses=await Promise.all([fetch(`data/${manifest.file}`),fetch(`data/${manifest.boundaryFile}`)]);if(responses.some(r=>!r.ok))throw new Error("Data unavailable");
  const [snapshot,city]=await Promise.all(responses.map(r=>r.json()));data=snapshot;
  if(data.schemaVersion!==1||data.rows.length!==manifest.rows||data.apartments.length!==manifest.apartments||data.grids.length!==manifest.grids)throw new Error("Incomplete data");
  for(const a of data.apartments)apartments.set(a.id,a);
  const dongs=[...new Set(data.apartments.map(a=>a.dong))].sort((a,b)=>a.localeCompare(b,"ko"));
  for(const dong of dongs){const opt=text("option",dong);opt.value=dong;$("dong").append(opt);}
  defaultFilters();controlsFromState();sourceInfo();initializeMap(city);wireControls();
  $("data-period").textContent=`${manifest.dateMin.slice(0,7).replace("-",".")}–${manifest.dateMax.slice(0,7).replace("-",".")} · 지도 연결 거래 ${nfmt(manifest.rows)}건`;
  worker=new Worker(new URL("worker.mjs",import.meta.url),{type:"module"});
  worker.onmessage=({data:next})=>{
    if(next.ready){request();return;}if(next.id!==sequence)return;
    if(next.error){$("load-status").textContent=next.error;$("load-status").hidden=false;return;}
    result=next;window.__siheungMetrics={rows:data.rows.length,computeMs:next.elapsedMs,selectionRows:next.summary.count};
    $("load-status").hidden=true;$("charts").setAttribute("aria-busy","false");renderSummary();updateMap();renderCharts();rebuildTable();renderSelected();
  };
  worker.onerror=()=>{$("load-status").hidden=false;$("load-status").textContent="브라우저에서 거래 계산을 시작하지 못했습니다. 최신 브라우저로 다시 열어 주세요.";};
  worker.postMessage({snapshot:data});
}
initialize().catch(()=>{$("load-status").hidden=false;$("load-status").textContent="거래 자료를 불러오지 못했습니다. 새로고침해 주세요. 계속 실패하면 하단 Shiny 버전을 이용할 수 있습니다.";});
