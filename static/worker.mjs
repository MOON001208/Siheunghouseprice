import { analyze, monthlySeries, linearFit, apartmentPca, densitySeries } from "./engine.mjs";
let data, baseKey, baseData;
onmessage = ({ data: message }) => {
  const { id, filters } = message;
  try {
    if (message.snapshot) { data = message.snapshot; postMessage({ ready: true }); return; }
    if (!data) throw new Error("Data is not loaded");
    const start = performance.now(), result = analyze(data, filters);
    const key = JSON.stringify([filters.area,filters.built,filters.dates]);
    if (key !== baseKey) {
      const monthly = monthlySeries(data,result.baseline);
      baseData = { density:densitySeries(data,result.baseline), monthly, fit:linearFit(monthly) }; baseKey = key;
    }
    const focused = Boolean(filters.dong || filters.apartmentIds.length || filters.gridIds.length);
    const monthly = monthlySeries(data,result.selected);
    const apartmentSeries = filters.apartmentIds.map(aptId=>{
      const indices=result.selected.filter(i=>data.apartments[data.rows[i][0]].id===aptId);
      const points=monthlySeries(data,indices);
      return {id:aptId,points,fit:linearFit(points)};
    });
    postMessage({ id, ...result, focused, base:baseData,
      focus:{density:focused?densitySeries(data,result.selected):null,monthly,fit:linearFit(monthly)},
      pca:focused?apartmentPca(data,result.selected):null,apartmentSeries,elapsedMs:performance.now()-start });
  } catch (e) { postMessage({ id,error:"거래 자료 계산에 문제가 생겼습니다. 새로고침해 주세요." }); }
};
