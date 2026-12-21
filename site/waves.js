// Project two sheets of points around the mark. Redraw only on resize or theme change.
(() => {
  const canvas = document.querySelector('.art canvas');
  const ctx = canvas.getContext('2d');
  if (!ctx) return;
  function paint() {
    const scale = Math.min(2, devicePixelRatio || 1);
    canvas.width = canvas.clientWidth * scale;
    canvas.height = canvas.clientHeight * scale;
    ctx.scale(canvas.width / 1000, canvas.height / 600);
    const light = document.documentElement.classList.contains('light');
    const gradient = ctx.createLinearGradient(125, 150, 922, 390);
    const colors = light ? ['#009179','#097da9','#4849ac','#7347c3'] :
                           ['#3bfddd','#30d9ff','#5980ff','#ac7aff'];
    colors.forEach((color, i) => gradient.addColorStop(i / 3, color));
    ctx.fillStyle = ctx.strokeStyle = gradient;
    let seed = 720;
    function random() {
      seed = (seed * 16807) % 2147483647;
      return seed / 2147483647;
    }
    function star(x, y, r) {
      ctx.beginPath();
      ctx.arc(x, y, r, 0, 2 * Math.PI);
      ctx.fill();
    }
    // Scattered points and registration crosses.
    for (let i = 0; i < 510; i++) {
      ctx.globalAlpha = .13 + random() * .68;
      star(random() * 1000, 20 + random() * 560, random() ** 3 * 1.65 + .28);
    }
    for (let x = 126; x < 990; x += 162) {
      for (let y = 68; y < 580; y += 108) {
        if (random() < .5) continue;
        ctx.globalAlpha = .42;
        ctx.fillRect(x - 4, y, 9, 1);
        ctx.fillRect(x, y - 4, 1, 9);
      }
    }
    function height(x, z, sheet) {
      if (sheet === 0) {
        return 317 - 80 * Math.sin(.0085 * x + 1.3 * z - .8) +
          (125 * Math.cos(x * .009 + z * 2.4) + 45) * z - .31 * (x - 474);
      }
      return 315 - 99 * Math.sin(.008 * x - .94 - z * .97) +
        z * 110 * Math.cos(x * .011 - z * 3.2) + .15 * (x - 430);
    }
    for (const sheet of [1, 0]) {
      for (let row = 0; row < 42; row++) {
        const z = (row - 21) / 21;
        const alpha = .84 - .52 * Math.abs(z);
        ctx.globalAlpha = row % 9 === 0 ? alpha * .58 : alpha * .18;
        ctx.lineWidth = row % 9 === 0 ? .9 : .52;
        ctx.beginPath();
        for (let x = 0; x <= 1000; x += 3) ctx.lineTo(x, height(x, z, sheet));
        ctx.stroke();
        for (let x = row * .8; x < 1000; x += 6) {
          const y = height(x, z, sheet);
          ctx.globalAlpha = alpha * (.4 + random() * .6);
          star(x, y, .63 + random() * .41);
          if (random() < .006) {
            ctx.globalAlpha = .92;
            star(x, y, 2.1);
            ctx.globalAlpha = .14;
            star(x, y, 5);
          }
        }
      }
    }
  }
  new ResizeObserver(paint).observe(canvas);
  new MutationObserver(paint).observe(document.documentElement, {attributes:true, attributeFilter:['class']});
})();
