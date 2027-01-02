import {cells, previousRow, rgb} from './display.mjs';

let graphemes;

// Keep fallback glyphs on the same cell grid used for hit testing. Draw
// ordinary runs in one call, keeping combining marks with their bases.
function glyphs(ctx, text, x, y, width) {
  if (/^[ -~]*$/u.test(text)) {
    ctx.fillText(text, x, y);
    return;
  }
  graphemes ??= new Intl.Segmenter(undefined, {granularity: 'grapheme'});
  let start = 0;
  for (const {index, segment} of graphemes.segment(text)) {
    if (segment.length === 1 && segment <= '~') continue;
    if (start < index) {
      ctx.fillText(text.slice(start, index), x, y);
      x += (index - start) * width;
    }
    const advance = cells(segment) * width;
    ctx.fillText(segment, x, y, advance || width);
    x += advance;
    start = index + segment.length;
  }
  if (start < text.length) ctx.fillText(text.slice(start), x, y);
}

function paintRow(ctx, grid, view, row) {
  const {cell, scale, background, text, face, region, selected} = grid;
  const line = view.screen[row], runs = view.faces?.[row], range = view.ranges[row];
  const top = Math.round(row * cell.height * scale) / scale;
  const bottom = Math.round((row + 1) * cell.height * scale) / scale;
  // Clip ink from unusually tall glyphs to the row we can invalidate.
  ctx.save();
  ctx.beginPath();
  ctx.rect(0, top, ctx.canvas.width / scale, bottom - top);
  ctx.clip();
  ctx.fillStyle = background;
  ctx.fillRect(0, top, ctx.canvas.width / scale, bottom - top);
  let x = 0, offset = 0, run = 0;
  while (offset < line.length) {
    // Both face runs and the region are UTF-16 offsets in printable text.
    // A region can interrupt a face or cover several separate faces.
    const highlighted = range && offset >= range[0] && offset < range[1];
    let end = line.length, color = text, fill, border = false, mode = false, indicator;
    if (highlighted) {
      end = range[1];
      color = selected;
      fill = region;
    } else {
      if (range && offset < range[0]) end = range[0];
      while (runs && run < runs.length && runs[run + 1] <= offset) run += 3;
      if (runs && run < runs.length) {
        if (offset < runs[run]) end = Math.min(end, runs[run]);
        else {
          const name = runs[run + 2];
          if (Array.isArray(name)) {
            if (name[0] !== false) color = face(name[0]);
            if (!grid.forced) fill = face(name[1]);
          } else if (name === 'vertical-border') border = true;
          else if (name === 'left-truncation' || name === 'right-truncation' || name === 'fringe') {
            color = face('shadow');
            if (name !== 'fringe') indicator = name === 'left-truncation' ? '←' : '→';
          }
          else if (name === 'mode-line' || name === 'mode-line-inactive') {
            mode = true;
            color = face(name + '-text');
            fill = face(name);
          }
          else color = face(name);
          end = Math.min(end, runs[run + 1]);
        }
      }
    }
    const piece = line.slice(offset, end), advance = cells(piece) * cell.width;
    if (fill) {
      ctx.fillStyle = fill;
      ctx.fillRect(x, top, advance, bottom - top);
    }
    if (border || mode) {
      // Share a device-pixel boundary between successive rows. Keep
      // the entire cell available for grabbing the narrow divider.
      const rule = Math.max(1, Math.round(scale)) / scale;
      ctx.fillStyle = text;
      ctx.globalAlpha = grid.forced ? 1 : 0.35;
      if (border) ctx.fillRect(Math.round((x + (advance - rule) / 2) * scale) / scale,
        top, rule, bottom - top);
      else ctx.fillRect(x, bottom - rule, advance, rule);
      ctx.globalAlpha = 1;
    }
    if (!border) {
      ctx.fillStyle = color;
      glyphs(ctx, indicator ?? piece, x, (top + bottom) / 2, cell.width);
    }
    x += advance;
    offset = end;
  }
  ctx.restore();
}

export function paintCanvas(ctx, grid, view, previous) {
  const {screen, scroll, rows} = view;
  const {cell, scale} = grid, surface = ctx.canvas;
  if (previous?.screen.length !== screen.length || previous.rows !== rows) previous = undefined;
  if (previous && scroll) {
    const step = cell.height * scale;
    // Never resample retained text. For fractional device-pixel rows the
    // rounded row boundaries can change when scrolling, so paint afresh.
    if (!Number.isInteger(step)) previous = undefined;
    else {
      const height = (rows - Math.abs(scroll)) * step;
      ctx.drawImage(surface, 0, Math.max(0, scroll) * step, surface.width, height,
        0, Math.max(0, -scroll) * cell.height, surface.width / scale, height / scale);
    }
  }
  if (!previous) {
    ctx.fillStyle = grid.background;
    ctx.fillRect(0, 0, surface.width / scale, surface.height / scale);
  }
  for (let i = 0; i < rows; ++i) {
    const j = previousRow(i, rows, scroll);
    const range = view.ranges[i], old = previous?.ranges[j];
    if (previous && screen[i] === previous.screen[j] && view.faces?.[i] === previous.faces?.[j] &&
        range?.[0] === old?.[0] && range?.[1] === old?.[1]) continue;
    paintRow(ctx, grid, view, i);
  }
}

export function canvasDisplay(surface) {
  const ctx = surface.getContext?.('2d', {alpha: false});
  if (!ctx || !Intl.Segmenter) return;
  const lines = surface.parentElement;
  const contrast = matchMedia('(forced-colors: active)');
  let grid, previous;
  function resize(cell) {
    const scale = devicePixelRatio;
    const box = lines.getBoundingClientRect();
    const width = Math.max(1, Math.round(box.width * scale));
    const height = Math.max(1, Math.round(box.height * scale));
    if (grid?.scale === scale && width === surface.width && height === surface.height &&
        grid.cell.width === cell.width && grid.cell.height === cell.height) return;
    const style = getComputedStyle(lines);
    const color = key => style.getPropertyValue('--' + key).trim();
    const palette = new Map();
    grid = {scale, cell, forced: contrast.matches, background: color('background'), text: color('text'),
      region: color('region'), selected: color('selected') || color('text'),
      face(name) {
        const fallback = name === 'mode-line' || name === 'mode-line-inactive' ? grid.background : grid.text;
        if (contrast.matches) return fallback;
        if (rgb(name)) return name;
        if (!palette.has(name)) palette.set(name, color(name) || fallback);
        return palette.get(name);
      }};
    const font = [style.fontStyle, style.fontWeight, style.fontSize, style.fontFamily].join(' ');
    surface.width = width;
    surface.height = height;
    surface.style.width = width / scale + 'px';
    surface.style.height = height / scale + 'px';
    ctx.setTransform(scale, 0, 0, scale, 0, 0);
    ctx.font = font;
    ctx.fontKerning = 'none';
    ctx.textBaseline = 'middle';
    if (previous) paintCanvas(ctx, grid, previous);
  }
  function redraw() {
    if (!grid) return;
    const cell = grid.cell;
    grid = undefined;
    resize(cell);
  }
  surface.addEventListener('contextrestored', redraw);
  contrast.addEventListener('change', redraw);
  return {
    resize,
    redraw,
    draw(view) {
      paintCanvas(ctx, grid, view, previous);
      previous = view;
    },
    close() {
      surface.removeEventListener('contextrestored', redraw);
      contrast.removeEventListener('change', redraw);
    },
  };
}
