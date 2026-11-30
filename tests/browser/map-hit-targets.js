// Run through `orca eval --expression` in apartment mode after map movement settles.
// This checks the browser's actual pointer target, without dispatching marker events.
(() => {
  const mode = document.querySelector('input[name="map_mode"]:checked')?.value;
  if (mode !== 'apt') throw new Error('Switch to apartment mode first');
  const mapRect = document.getElementById('map').getBoundingClientRect();
  const points = [...document.querySelectorAll('#map path.leaflet-interactive')]
    .filter(point => ['#146780', '#cf593f'].includes(point.getAttribute('fill')))
    .map(point => {
      const rect = point.getBoundingClientRect();
      const x = rect.x + rect.width / 2;
      const y = rect.y + rect.height / 2;
      const target = document.elementFromPoint(x, y);
      return { x, y, width: rect.width, directHit: target === point,
        pane: target?.closest('.leaflet-pane')?.className || '' };
    })
    .filter(point => point.width > 2 && point.x > mapRect.left + 25 &&
      point.x < mapRect.right - 25 && point.y > mapRect.top + 45 &&
      point.y < mapRect.bottom - 25);
  if (!points.length) throw new Error('No visible apartment dots; move or zoom the map');
  const blocked = points.filter(point => /leaflet-(grids_pane|selection_pane)-pane/.test(point.pane));
  if (blocked.length) throw new Error(`${blocked.length} apartment dots are blocked by grid polygons`);
  const target = points.find(point => point.directHit);
  if (!target) throw new Error('No apartment dot receives pointer input; expand a cluster');
  return { checked: points.length, hittable: points.filter(point => point.directHit).length,
    target: { x: Math.round(target.x), y: Math.round(target.y) } };
})();
