// A loss landscape with three ridges and a winding valley.
const descent = (() => {
  function loss(x, z) {
    return .5 + .21 * (x - .15) ** 2 + .06 * z * z
      + .95 * Math.exp(-6 * (x + .72) ** 2 - 7.5 * (z + .61) ** 2)
      + 1.12 * Math.exp(-5 * (x - .44) ** 2 - 5 * (z + .51) ** 2)
      + .63 * Math.exp(-6 * (x + .7) ** 2 - 10 * (z - .75) ** 2)
      - .5 * Math.exp(-1.6 * (x - .62) ** 2 - 3.1 * (z - .25) ** 2);
  }

  function project(x, z) {
    return [220 + 145 * x - 62 * z, 238 + 16 * x + 70 * z - 96 * loss(x, z)];
  }

  function gradient(x, z) {
    const h = .0001;
    return [
      (loss(x + h, z) - loss(x - h, z)) / (2 * h),
      (loss(x, z + h) - loss(x, z - h)) / (2 * h)
    ];
  }

  // Paint from back to front once. Shading follows the normal of each patch.
  function landscape() {
    const mesh = document.createElement('canvas');
    mesh.width = 880;
    mesh.height = 584;
    const ctx = mesh.getContext('2d');
    ctx.scale(2, 2);
    ctx.lineJoin = 'round';
    const n = 36;
    const rows = Array.from({length: n + 1}, (_, j) =>
      Array.from({length: n + 1}, (_, i) => project(2 * i / n - 1, 2 * j / n - 1)));
    for (let j = 0; j < n; j++) {
      for (let i = 0; i < n; i++) {
        const [dx, dz] = gradient((2 * i + 1) / n - 1, (2 * j + 1) / n - 1);
        const light = (.8 * dx - .35 * dz + .48) / Math.hypot(dx, dz, 1);
        const shade = Math.round(47 * (1 - light));
        ctx.beginPath();
        ctx.moveTo(...rows[j][i]);
        ctx.lineTo(...rows[j][i + 1]);
        ctx.lineTo(...rows[j + 1][i + 1]);
        ctx.lineTo(...rows[j + 1][i]);
        ctx.closePath();
        ctx.fillStyle = `rgb(${248 - 1.88 * shade},${250 - 1.45 * shade},${255 - .44 * shade})`;
        ctx.fill();
        ctx.strokeStyle = 'rgba(34, 69, 204, .62)';
        ctx.lineWidth = .65;
        ctx.stroke();
      }
    }
    return mesh;
  }

  // Integrate in parameter space, then project each intermediate sample onto
  // the mesh. Long steps have more screen time than the final refinements.
  const steps = [[-.77, -.57]];
  const times = [0];
  for (let k = 0; k < 23; k++) {
    const [x, z] = steps[k];
    const [dx, dz] = gradient(x, z);
    steps.push([x - .18 * dx, z - .18 * dz]);
    times.push(times[k] + .16 + .53 * Math.hypot(dx, dz));
  }
  const last = steps.length - 1;
  const duration = times[last];
  let mesh;

  return function descent({c, line, dot, label}, p, t) {
    mesh ??= landscape();
    c.save();
    c.globalAlpha = 1;
    c.drawImage(mesh, 0, 0, 440, 292);
    const clock = (t + .6 * p) % (duration + 1.4);
    const k = times.findLastIndex(time => time <= clock);
    const fraction = k === last ? 0 : (clock - times[k]) / (times[k + 1] - times[k]);
    const [x, z] = steps[k];
    const next = steps[Math.min(last, k + 1)];
    const u = x + (next[0] - x) * fraction;
    const v = z + (next[1] - z) * fraction;
    const point = project(u, v);
    const path = steps.slice(0, k + 1).map(pair => project(...pair));
    path.push(point);
    const vermilion = '#e74617';
    line(path, '#fff3d4', .94, 5);
    line(path, vermilion, 1, 2.4);
    for (const pos of path) dot(...pos, 2.6, vermilion);
    dot(...point, 13 + Math.sin(t * 4) * 2, vermilion, .19);
    dot(...point, 8, '#fff4d4');
    dot(...point, 6, vermilion);
    dot(point[0] - 1, point[1] - 1, 2.5, '#ffc35d');
    c.textAlign = 'left';
    label('k = ' + k, 12, 24, vermilion);
    label('L = ' + loss(u, v).toFixed(3), 12, 42, '#244cde');
    c.restore();
  };
})();
