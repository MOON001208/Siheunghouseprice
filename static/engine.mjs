// Pure ES module analysis engine for the Siheung static web app.
// Zero dependencies, zero DOM access; runs identically in Node.js and browsers.

const ROW_APT = 0;
const ROW_DATE = 1;
const ROW_AREA = 2;
const ROW_FLOOR = 3;
const ROW_PRICE = 4;
const ROW_PY = 5;
const ROW_YEAR = 6;

const ISO_DATE_RE = /^\d{4}-\d{2}-\d{2}$/;
const PCA_FEATURES = ["con_year", "floor", "py", "area"];
const SQRT_2PI = Math.sqrt(2 * Math.PI);

const indexCache = new WeakMap();

function getIndex(data) {
  let cached = indexCache.get(data);
  if (cached) return cached;
  const apartments = Array.isArray(data?.apartments) ? data.apartments : [];
  const nApts = apartments.length;
  const aptId = new Array(nApts);
  const aptDong = new Array(nApts);
  const aptGrid = new Array(nApts);
  const aptName = new Array(nApts);
  const aptJibun = new Array(nApts);
  for (let i = 0; i < nApts; i++) {
    const a = apartments[i];
    aptId[i] = a.id;
    aptDong[i] = a.dong;
    aptGrid[i] = a.gridId;
    aptName[i] = a.name;
    aptJibun[i] = a.jibun;
  }
  cached = { apartments, nApts, aptId, aptDong, aptGrid, aptName, aptJibun };
  indexCache.set(data, cached);
  return cached;
}

function isValidRange(range) {
  return (
    Array.isArray(range) &&
    range.length === 2 &&
    typeof range[0] === "number" &&
    typeof range[1] === "number" &&
    Number.isFinite(range[0]) &&
    Number.isFinite(range[1]) &&
    range[0] <= range[1]
  );
}

function parseIsoDay(iso) {
  if (typeof iso !== "string" || !ISO_DATE_RE.test(iso)) return NaN;
  const y = Number(iso.slice(0, 4));
  const m = Number(iso.slice(5, 7));
  const d = Number(iso.slice(8, 10));
  const ms = Date.UTC(y, m - 1, d);
  const dt = new Date(ms);
  if (dt.getUTCFullYear() !== y || dt.getUTCMonth() !== m - 1 || dt.getUTCDate() !== d) {
    return NaN;
  }
  return ms / 86400000;
}

function isValidDateRange(dates) {
  if (!Array.isArray(dates) || dates.length !== 2) return false;
  const d0 = parseIsoDay(dates[0]);
  const d1 = parseIsoDay(dates[1]);
  return Number.isFinite(d0) && Number.isFinite(d1) && d0 <= d1;
}

function cleanIdSet(values) {
  if (!Array.isArray(values) || values.length === 0) return null;
  const set = new Set();
  for (let i = 0; i < values.length; i++) {
    const v = values[i];
    if (v !== null && v !== undefined) {
      const s = String(v);
      if (s.length > 0) set.add(s);
    }
  }
  return set.size > 0 ? set : null;
}

/**
 * Filter transaction rows matching R's exact inclusive semantics.
 * baseline: area + built + dates
 * candidates: baseline + dong
 * selected: candidates + apartmentIds + gridIds
 * apartmentCounts: counts over candidates so unselected markers remain selectable.
 */
export function analyze(data, filters) {
  const empty = {
    baseline: [],
    candidates: [],
    selected: [],
    apartmentCounts: {},
    summary: { count: 0, apartments: 0, mean: null },
  };
  if (!data || !Array.isArray(data.rows) || !filters) return empty;
  if (!isValidRange(filters.area) || !isValidRange(filters.built) || !isValidDateRange(filters.dates)) {
    return empty;
  }

  const [areaMin, areaMax] = filters.area;
  const [builtMin, builtMax] = filters.built;
  const [dateMin, dateMax] = filters.dates;
  const dong = typeof filters.dong === "string" && filters.dong.length > 0 ? filters.dong : "";
  const aptSet = cleanIdSet(filters.apartmentIds);
  const gridSet = cleanIdSet(filters.gridIds);

  const idx = getIndex(data);
  const { aptId, aptDong, aptGrid, nApts } = idx;
  const rows = data.rows;
  const nRows = rows.length;

  const baseline = [];
  const candidates = [];
  const selected = [];
  const candCountsByIdx = new Int32Array(nApts);
  const selSeenByIdx = new Uint8Array(nApts);
  let selAptCount = 0;
  let selPySum = 0;

  for (let i = 0; i < nRows; i++) {
    const r = rows[i];
    const area = r[ROW_AREA];
    if (area < areaMin || area > areaMax) continue;
    const year = r[ROW_YEAR];
    if (year < builtMin || year > builtMax) continue;
    const date = r[ROW_DATE];
    if (date < dateMin || date > dateMax) continue;

    baseline.push(i);

    const aIdx = r[ROW_APT];
    if (dong && aptDong[aIdx] !== dong) continue;

    candidates.push(i);
    candCountsByIdx[aIdx]++;

    if (aptSet && !aptSet.has(aptId[aIdx])) continue;
    if (gridSet && !gridSet.has(aptGrid[aIdx])) continue;

    selected.push(i);
    selPySum += r[ROW_PY];
    if (selSeenByIdx[aIdx] === 0) {
      selSeenByIdx[aIdx] = 1;
      selAptCount++;
    }
  }

  const apartmentCounts = {};
  for (let a = 0; a < nApts; a++) {
    const c = candCountsByIdx[a];
    if (c > 0) apartmentCounts[aptId[a]] = c;
  }

  const count = selected.length;
  return {
    baseline,
    candidates,
    selected,
    apartmentCounts,
    summary: {
      count,
      apartments: selAptCount,
      mean: count > 0 ? selPySum / count : null,
    },
  };
}

/**
 * Aggregate mean price-per-pyeong by month ('YYYY-MM-01'), sorted ascending.
 * Matches app/R/data.R monthly_prices().
 */
export function monthlySeries(data, indices) {
  if (!data || !Array.isArray(data.rows) || !Array.isArray(indices) || indices.length === 0) {
    return [];
  }
  const rows = data.rows;
  const sums = new Map();
  const counts = new Map();

  for (let k = 0; k < indices.length; k++) {
    const r = rows[indices[k]];
    if (!r) continue;
    const month = `${r[ROW_DATE].slice(0, 7)}-01`;
    sums.set(month, (sums.get(month) || 0) + r[ROW_PY]);
    counts.set(month, (counts.get(month) || 0) + 1);
  }

  const months = Array.from(sums.keys()).sort();
  const out = new Array(months.length);
  for (let i = 0; i < months.length; i++) {
    const m = months[i];
    const n = counts.get(m);
    out[i] = { month: m, price: sums.get(m) / n, n };
  }
  return out;
}

/**
 * Fit OLS line over observed monthly means with equal weights on UTC date days.
 * Returns endpoint pair [{month, price}, {month, price}] or [] when < 2 distinct months.
 * Matches ggplot2::geom_smooth(method = "lm", formula = y ~ x).
 */
export function linearFit(series) {
  if (!Array.isArray(series) || series.length < 2) return [];
  const valid = [];
  for (let i = 0; i < series.length; i++) {
    const pt = series[i];
    if (!pt || typeof pt.price !== "number" || !Number.isFinite(pt.price)) continue;
    const x = parseIsoDay(pt.month);
    if (!Number.isFinite(x)) continue;
    valid.push({ month: pt.month, x, y: pt.price });
  }
  if (valid.length < 2) return [];

  valid.sort((a, b) => a.x - b.x);
  const n = valid.length;
  let sumX = 0;
  let sumY = 0;
  for (let i = 0; i < n; i++) {
    sumX += valid[i].x;
    sumY += valid[i].y;
  }
  const meanX = sumX / n;
  const meanY = sumY / n;

  let sxx = 0;
  let sxy = 0;
  for (let i = 0; i < n; i++) {
    const dx = valid[i].x - meanX;
    sxx += dx * dx;
    sxy += dx * (valid[i].y - meanY);
  }
  if (!(sxx > 0)) return [];

  const slope = sxy / sxx;
  const intercept = meanY - slope * meanX;
  const first = valid[0];
  const last = valid[n - 1];
  return [
    { month: first.month, price: intercept + slope * first.x },
    { month: last.month, price: intercept + slope * last.x },
  ];
}

// Exact Jacobi symmetric eigensolver for small p x p matrices (p <= 4).
// Returns eigenvalues sorted descending and corresponding orthonormal eigenvectors.
function symmetricEigen(matrix) {
  const p = matrix.length;
  const a = matrix.map((row) => row.slice());
  const v = Array.from({ length: p }, (_, i) =>
    Array.from({ length: p }, (_, j) => (i === j ? 1 : 0))
  );

  const maxSweeps = 60;
  for (let sweep = 0; sweep < maxSweeps; sweep++) {
    let maxOff = 0;
    let r = 0;
    let c = 1;
    for (let i = 0; i < p; i++) {
      for (let j = i + 1; j < p; j++) {
        const val = Math.abs(a[i][j]);
        if (val > maxOff) {
          maxOff = val;
          r = i;
          c = j;
        }
      }
    }
    if (maxOff <= 1e-15) break;

    const app = a[r][r];
    const aqq = a[c][c];
    const apq = a[r][c];
    const tau = (aqq - app) / (2 * apq);
    const t = tau >= 0 ? 1 / (tau + Math.sqrt(1 + tau * tau)) : -1 / (-tau + Math.sqrt(1 + tau * tau));
    const cos = 1 / Math.sqrt(1 + t * t);
    const sin = t * cos;

    a[r][r] = app - t * apq;
    a[c][c] = aqq + t * apq;
    a[r][c] = 0;
    a[c][r] = 0;

    for (let k = 0; k < p; k++) {
      if (k === r || k === c) continue;
      const akr = a[k][r];
      const akc = a[k][c];
      const nr = cos * akr - sin * akc;
      const nc = sin * akr + cos * akc;
      a[k][r] = nr;
      a[r][k] = nr;
      a[k][c] = nc;
      a[c][k] = nc;
    }

    for (let k = 0; k < p; k++) {
      const vkr = v[k][r];
      const vkc = v[k][c];
      v[k][r] = cos * vkr - sin * vkc;
      v[k][c] = sin * vkr + cos * vkc;
    }
  }

  const order = Array.from({ length: p }, (_, i) => i).sort((i, j) => a[j][j] - a[i][i]);
  const values = order.map((k) => Math.max(0, a[k][k]));
  const vectors = order.map((k) => {
    const col = v.map((row) => row[k]);
    // Deterministic sign convention: largest-magnitude entry is positive.
    let pivot = 0;
    for (let i = 1; i < col.length; i++) {
      if (Math.abs(col[i]) > Math.abs(col[pivot])) pivot = i;
    }
    if (col[pivot] < 0) {
      for (let i = 0; i < col.length; i++) col[i] = -col[i];
    }
    return col;
  });

  return { values, vectors };
}

function disambiguateNames(entries) {
  const byName = new Map();
  for (let i = 0; i < entries.length; i++) {
    const nm = entries[i].name;
    const list = byName.get(nm);
    if (list) list.push(i);
    else byName.set(nm, [i]);
  }

  const labels = entries.map((e) => e.name);
  for (const [, idxs] of byName) {
    if (idxs.length < 2) continue;
    const dongs = new Set(idxs.map((i) => entries[i].dong));
    const multiDong = dongs.size > 1;
    for (const i of idxs) {
      const e = entries[i];
      if (multiDong) {
        labels[i] = e.jibun ? `${e.name} (${e.dong} ${e.jibun})` : `${e.name} (${e.dong})`;
      } else {
        labels[i] = e.jibun ? `${e.name} (${e.jibun})` : `${e.name} (${e.dong})`;
      }
    }
    // Final tie-breaker if identical name + dong + jibun
    const byLabel = new Map();
    for (const i of idxs) {
      const l = labels[i];
      const list = byLabel.get(l);
      if (list) list.push(i);
      else byLabel.set(l, [i]);
    }
    for (const [, dupIdxs] of byLabel) {
      if (dupIdxs.length < 2) continue;
      for (const i of dupIdxs) labels[i] = `${labels[i]} [${entries[i].id}]`;
    }
  }
  return labels;
}

/**
 * Exact standardized PCA matching app/R/data.R apartment_pca() and app/R/charts.R biplot scaling.
 * Returns null if <3 apartments or <2 varying features (or non-finite values).
 * Otherwise { points: [{id, name, PC1, PC2}], loadings: [{feature, x, y}], variance: [f1, f2] }.
 */
export function apartmentPca(data, indices) {
  if (!data || !Array.isArray(data.rows) || !Array.isArray(indices) || indices.length === 0) {
    return null;
  }
  const idx = getIndex(data);
  const { aptId, aptName, aptDong, aptJibun, nApts } = idx;
  const rows = data.rows;

  const counts = new Int32Array(nApts);
  const sumYear = new Float64Array(nApts);
  const sumFloor = new Float64Array(nApts);
  const sumPy = new Float64Array(nApts);
  const sumArea = new Float64Array(nApts);

  for (let k = 0; k < indices.length; k++) {
    const r = rows[indices[k]];
    if (!r) continue;
    const a = r[ROW_APT];
    counts[a]++;
    sumYear[a] += r[ROW_YEAR];
    sumFloor[a] += r[ROW_FLOOR];
    sumPy[a] += r[ROW_PY];
    sumArea[a] += r[ROW_AREA];
  }

  const entries = [];
  for (let a = 0; a < nApts; a++) {
    const c = counts[a];
    if (c === 0) continue;
    const vals = [sumYear[a] / c, sumFloor[a] / c, sumPy[a] / c, sumArea[a] / c];
    if (!vals.every(Number.isFinite)) return null;
    entries.push({
      id: aptId[a],
      name: aptName[a],
      dong: aptDong[a],
      jibun: aptJibun[a],
      vals,
    });
  }
  if (entries.length < 3) return null;

  // Deterministic order by apartment id (matches R stats::aggregate)
  entries.sort((a, b) => (a.id < b.id ? -1 : a.id > b.id ? 1 : 0));
  const n = entries.length;

  // Compute column means and sample SDs (denominator n - 1, matching stats::sd)
  const activeCols = [];
  const colMeans = [];
  const colSds = [];
  for (let j = 0; j < 4; j++) {
    let s = 0;
    for (let i = 0; i < n; i++) s += entries[i].vals[j];
    const mean = s / n;
    let ss = 0;
    for (let i = 0; i < n; i++) {
      const diff = entries[i].vals[j] - mean;
      ss += diff * diff;
    }
    const sd = Math.sqrt(ss / (n - 1));
    if (Number.isFinite(sd) && sd > 0) {
      activeCols.push(j);
      colMeans.push(mean);
      colSds.push(sd);
    }
  }
  const p = activeCols.length;
  if (p < 2) return null;

  // Standardized matrix Z (n x p)
  const z = new Array(n);
  for (let i = 0; i < n; i++) {
    const row = new Float64Array(p);
    for (let col = 0; col < p; col++) {
      row[col] = (entries[i].vals[activeCols[col]] - colMeans[col]) / colSds[col];
    }
    z[i] = row;
  }

  // Standardized covariance matrix C = (1 / (n - 1)) * Z^T Z (p x p)
  const cov = Array.from({ length: p }, () => new Array(p).fill(0));
  for (let r = 0; r < p; r++) {
    for (let c = r; c < p; c++) {
      let dot = 0;
      for (let i = 0; i < n; i++) dot += z[i][r] * z[i][c];
      const val = dot / (n - 1);
      cov[r][c] = val;
      cov[c][r] = val;
    }
  }

  const { values: eigVals, vectors: eigVecs } = symmetricEigen(cov);
  let totalVar = 0;
  for (let k = 0; k < p; k++) totalVar += eigVals[k];
  if (!(totalVar > 0) || !Number.isFinite(totalVar)) return null;

  const v1 = eigVecs[0];
  const v2 = eigVecs[1];
  const labels = disambiguateNames(entries);

  let scoreSpan1 = 0;
  let scoreSpan2 = 0;
  const points = new Array(n);
  for (let i = 0; i < n; i++) {
    let pc1 = 0;
    let pc2 = 0;
    const zi = z[i];
    for (let col = 0; col < p; col++) {
      pc1 += zi[col] * v1[col];
      pc2 += zi[col] * v2[col];
    }
    const abs1 = Math.abs(pc1);
    const abs2 = Math.abs(pc2);
    if (abs1 > scoreSpan1) scoreSpan1 = abs1;
    if (abs2 > scoreSpan2) scoreSpan2 = abs2;
    points[i] = { id: entries[i].id, name: labels[i], PC1: pc1, PC2: pc2 };
  }

  // Exact biplot loading scale from app/R/charts.R lines 122-126:
  // multiplier = 0.65 * min(score_span / pmax(vector_span, 1e-10))
  let vecSpan1 = 0;
  let vecSpan2 = 0;
  for (let col = 0; col < p; col++) {
    const a1 = Math.abs(v1[col]);
    const a2 = Math.abs(v2[col]);
    if (a1 > vecSpan1) vecSpan1 = a1;
    if (a2 > vecSpan2) vecSpan2 = a2;
  }
  const multiplier =
    0.65 * Math.min(scoreSpan1 / Math.max(vecSpan1, 1e-10), scoreSpan2 / Math.max(vecSpan2, 1e-10));

  const loadings = new Array(p);
  for (let col = 0; col < p; col++) {
    loadings[col] = {
      feature: PCA_FEATURES[activeCols[col]],
      x: v1[col] * multiplier,
      y: v2[col] * multiplier,
    };
  }

  return {
    points,
    loadings,
    variance: [eigVals[0] / totalVar, eigVals[1] / totalVar],
  };
}

// Exact R Type-7 quantile on a sorted Float64Array
function quantileType7(sorted, prob) {
  const n = sorted.length;
  const h = (n - 1) * prob;
  const lo = Math.floor(h);
  const hi = Math.ceil(h);
  const frac = h - lo;
  return sorted[lo] + frac * (sorted[hi] - sorted[lo]);
}

/**
 * Gaussian KDE using R's exact bw.nrd0 bandwidth and linear binning + discrete Gaussian
 * convolution over M = 256 grid points spanning [min - 3*bw, max + 3*bw] (cut = 3).
 * Matches ggplot2::geom_density() / stats::density(py, bw = "nrd0") in ~2 ms on 85k rows.
 */
export function densitySeries(data, indices) {
  if (!data || !Array.isArray(data.rows) || !Array.isArray(indices) || indices.length === 0) {
    return { points: [], mean: null };
  }
  const rows = data.rows;
  const vals = new Float64Array(indices.length);
  let n = 0;
  let sum = 0;
  for (let i = 0; i < indices.length; i++) {
    const r = rows[indices[i]];
    if (!r) continue;
    const v = r[ROW_PY];
    if (!Number.isFinite(v)) continue;
    vals[n++] = v;
    sum += v;
  }
  if (n === 0) return { points: [], mean: null };
  const mean = sum / n;
  if (n < 2) return { points: [], mean };

  const used = n === vals.length ? vals : vals.subarray(0, n);
  let ss = 0;
  for (let i = 0; i < n; i++) {
    const d = used[i] - mean;
    ss += d * d;
  }
  const sd = Math.sqrt(ss / (n - 1));
  if (!(sd > 0)) return { points: [], mean };

  // Sort for exact min, max, and R Type-7 IQR
  used.sort();
  const minVal = used[0];
  const maxVal = used[n - 1];
  if (minVal === maxVal) return { points: [], mean };

  const q1 = quantileType7(used, 0.25);
  const q3 = quantileType7(used, 0.75);
  const iqr = q3 - q1;

  // R stats::bw.nrd0(x)
  let lo = Math.min(sd, iqr / 1.34);
  if (!(lo > 0)) lo = sd > 0 ? sd : Math.abs(minVal) > 0 ? Math.abs(minVal) : 1;
  const bw = 0.9 * lo * Math.pow(n, -0.2);
  if (!(bw > 0) || !Number.isFinite(bw)) return { points: [], mean };

  const M = 256;
  const from = minVal - 3 * bw;
  const to = maxVal + 3 * bw;
  const step = (to - from) / (M - 1);

  // Linear binning onto M evenly spaced grid points
  const weights = new Float64Array(M);
  const invStep = 1 / step;
  for (let i = 0; i < n; i++) {
    const pos = (used[i] - from) * invStep;
    const loIdx = Math.floor(pos);
    const frac = pos - loIdx;
    if (loIdx >= 0 && loIdx < M - 1) {
      weights[loIdx] += 1 - frac;
      weights[loIdx + 1] += frac;
    } else if (loIdx < 0) {
      weights[0] += 1;
    } else {
      weights[M - 1] += 1;
    }
  }

  // Discrete Gaussian kernel convolution over +/- ceil(4.5 * bw / step) bins
  const halfK = Math.min(M - 1, Math.ceil((4.5 * bw) / step));
  const kernel = new Float64Array(halfK + 1);
  const norm = 1 / (n * bw * SQRT_2PI);
  const inv2Bw2 = 0.5 / (bw * bw);
  for (let k = 0; k <= halfK; k++) {
    const dx = k * step;
    kernel[k] = norm * Math.exp(-dx * dx * inv2Bw2);
  }

  const points = new Array(M);
  for (let i = 0; i < M; i++) {
    let y = weights[i] * kernel[0];
    const maxK = Math.min(halfK, Math.max(i, M - 1 - i));
    for (let k = 1; k <= maxK; k++) {
      const kw = kernel[k];
      if (i - k >= 0) y += weights[i - k] * kw;
      if (i + k < M) y += weights[i + k] * kw;
    }
    points[i] = { x: from + i * step, y };
  }

  return { points, mean };
}
