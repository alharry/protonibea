// protonibea otolith viewer
// A two-layer canvas: the image (with CSS brightness/contrast filters) and an
// overlay for marks. All marks are kept in image pixel coordinates; R is the
// source of truth and sends the full set of marks after every change.
(function () {
  'use strict';

  const viewers = {};
  const pending = {};

  // The magnifier is on or off for all viewers (both tabs), so it stays as
  // set when changing image or tab.
  const loupe = { on: false, mag: 3 };
  const LOUPE_MAGS = [2, 3, 4, 6, 8, 10];
  function setLoupe(on) {
    loupe.on = !!on;
    Object.values(viewers).forEach((v) => {
      v.el.classList.toggle('pn-loupe-on', loupe.on);
      v.drawOverlay();
    });
    document.querySelectorAll('.pn-loupe-btn').forEach((b) => {
      b.classList.toggle('active', loupe.on);
      b.setAttribute('aria-pressed', loupe.on ? 'true' : 'false');
    });
  }

  const COLORS = {
    core: '#ff3b30',
    edge: '#00c7ff',
    transect: 'rgba(0, 199, 255, 0.85)',
    annulus: '#ffd60a',
    check: '#ff6ad5',
    scale: '#34c759',
    outline: 'rgba(0, 0, 0, 0.75)',
    measure: '#ff9f0a',
    reference: '#00c7ff'
  };

  class OtolithViewer {
    constructor(el) {
      this.el = el;
      this.id = el.id;
      this.imgCanvas = el.querySelector('canvas.pn-image');
      this.overlay = el.querySelector('canvas.pn-overlay');
      this.info = el.querySelector('.pn-info');
      this.ictx = this.imgCanvas.getContext('2d');
      this.octx = this.overlay.getContext('2d');
      this.img = null;
      this.needsFit = false;
      this.scale = 1;
      this.tx = 0;
      this.ty = 0;
      this.w = 1;
      this.h = 1;
      this.marks = { core: null, transects: [], marks: [], lines: [], scale: { points: [], label: '' } };
      // Tools this viewer offers (data-modes="pan scale core ..."); keys for
      // other tools are ignored.
      this.modes = (el.dataset.modes || '').split(/\s+/).filter(Boolean);
      this.mode = 'pan';
      this.modeInput = el.dataset.modeInput || null;
      this.drag = null;
      this.cursor = null;
      this.bind();
      new ResizeObserver(() => this.resize()).observe(el);
      this.resize();
    }

    // Geometry -------------------------------------------------------------
    resize() {
      const r = this.el.getBoundingClientRect();
      this.w = Math.max(1, r.width);
      this.h = Math.max(1, r.height);
      const dpr = window.devicePixelRatio || 1;
      for (const c of [this.imgCanvas, this.overlay]) {
        c.width = Math.round(this.w * dpr);
        c.height = Math.round(this.h * dpr);
        c.style.width = this.w + 'px';
        c.style.height = this.h + 'px';
      }
      if ((this.needsFit || !this.userMoved) && this.img && this.w > 1 && this.h > 1) this.fit();
      this.draw();
    }

    toImage(sx, sy) {
      return { x: (sx - this.tx) / this.scale, y: (sy - this.ty) / this.scale };
    }

    toScreen(x, y) {
      return { x: x * this.scale + this.tx, y: y * this.scale + this.ty };
    }

    fit() {
      if (!this.img) return;
      if (this.w <= 1 || this.h <= 1) { this.needsFit = true; return; }
      const iw = this.img.naturalWidth, ih = this.img.naturalHeight;
      this.scale = Math.min(this.w / iw, this.h / ih) * 0.96;
      this.tx = (this.w - iw * this.scale) / 2;
      this.ty = (this.h - ih * this.scale) / 2;
      this.needsFit = false;
      this.draw();
    }

    zoomAt(sx, sy, factor) {
      if (!this.img) return;
      const p = this.toImage(sx, sy);
      this.scale = Math.min(60, Math.max(0.01, this.scale * factor));
      this.tx = sx - p.x * this.scale;
      this.ty = sy - p.y * this.scale;
      this.draw();
    }

    // Drawing --------------------------------------------------------------
    draw() {
      const dpr = window.devicePixelRatio || 1;
      const c = this.ictx;
      c.setTransform(dpr, 0, 0, dpr, 0, 0);
      c.clearRect(0, 0, this.w, this.h);
      if (this.img) {
        c.imageSmoothingEnabled = this.scale < 3;
        c.drawImage(this.img, this.tx, this.ty,
          this.img.naturalWidth * this.scale, this.img.naturalHeight * this.scale);
      }
      this.drawOverlay();
      this.updateInfo();
    }

    line(ctx, a, b, color, width, dash) {
      ctx.setLineDash(dash || []);
      ctx.lineCap = 'round';
      ctx.strokeStyle = COLORS.outline;
      ctx.lineWidth = width + 2.5;
      ctx.beginPath(); ctx.moveTo(a.x, a.y); ctx.lineTo(b.x, b.y); ctx.stroke();
      ctx.strokeStyle = color;
      ctx.lineWidth = width;
      ctx.beginPath(); ctx.moveTo(a.x, a.y); ctx.lineTo(b.x, b.y); ctx.stroke();
      ctx.setLineDash([]);
    }

    cross(ctx, p, color, size) {
      this.line(ctx, { x: p.x - size, y: p.y }, { x: p.x + size, y: p.y }, color, 2);
      this.line(ctx, { x: p.x, y: p.y - size }, { x: p.x, y: p.y + size }, color, 2);
    }

    dot(ctx, p, color, r) {
      ctx.beginPath();
      ctx.arc(p.x, p.y, r, 0, 2 * Math.PI);
      ctx.fillStyle = color;
      ctx.fill();
      ctx.lineWidth = 1.5;
      ctx.strokeStyle = COLORS.outline;
      ctx.stroke();
    }

    label(ctx, text, p, color) {
      ctx.font = 'bold 13px system-ui, sans-serif';
      ctx.lineWidth = 3.5;
      ctx.strokeStyle = COLORS.outline;
      ctx.strokeText(text, p.x, p.y);
      ctx.fillStyle = color;
      ctx.fillText(text, p.x, p.y);
    }

    drawOverlay() {
      const dpr = window.devicePixelRatio || 1;
      const c = this.octx;
      c.setTransform(dpr, 0, 0, dpr, 0, 0);
      c.clearRect(0, 0, this.w, this.h);
      if (!this.img) return;
      this.drawMarks(c, (p) => this.toScreen(p.x, p.y));
      this.drawLoupe(c);
    }

    // Draw the marks, with S mapping image to canvas coordinates.
    drawMarks(c, S) {
      const m = this.marks;

      // Scale bar
      const sp = m.scale.points.map(S);
      if (sp.length === 2) this.line(c, sp[0], sp[1], COLORS.scale, 2.5);
      sp.forEach((p) => this.dot(c, p, COLORS.scale, 4));
      if (sp.length === 2 && m.scale.label) {
        this.label(c, m.scale.label,
          { x: (sp[0].x + sp[1].x) / 2 + 6, y: (sp[0].y + sp[1].y) / 2 - 8 }, COLORS.scale);
      }

      // Transects
      m.transects.forEach((t) => {
        const pts = t.points.map(S);
        const width = t.active ? 2.5 : 1.5;
        for (let i = 1; i < pts.length; i++) {
          this.line(c, pts[i - 1], pts[i], COLORS.transect, width, t.active ? [] : [6, 4]);
        }
        pts.slice(1, -1).forEach((p) => this.dot(c, p, COLORS.transect, 3));
        if (pts.length >= 2) {
          const e = pts[pts.length - 1];
          this.dot(c, e, COLORS.transect, 5.5);
          this.label(c, t.id + (t.label ? ' ' + t.label : '') + (t.primary ? ' \u2605' : ''),
            { x: e.x + 9, y: e.y - 8 }, COLORS.transect);
        }
        // Rubber band from the last vertex to the cursor while drawing
        if (t.active && this.mode === 'transect' && this.cursor && !this.drag && pts.length) {
          this.line(c, pts[pts.length - 1], this.cursor, 'rgba(0, 199, 255, 0.5)', 1, [3, 3]);
        }
      });

      // Measurement lines
      m.lines.forEach((l) => {
        const pts = l.points.map(S);
        const color = l.reference ? COLORS.reference : COLORS.measure;
        const width = l.active ? 3 : 2;
        for (let i = 1; i < pts.length; i++) this.line(c, pts[i - 1], pts[i], color, width);
        pts.forEach((p, i) => { if (!(l.kind === 'radius' && i === 0)) this.dot(c, p, color, 4); });
        if (pts.length >= 2 && l.label) {
          const e = pts[pts.length - 1];
          this.label(c, l.label, { x: e.x + 9, y: e.y - 8 }, color);
        }
        if (l.active && this.mode === 'measure' && this.cursor && !this.drag && pts.length &&
            (l.kind === 'path' || (l.kind === 'line' && pts.length === 1))) {
          this.line(c, pts[pts.length - 1], this.cursor, 'rgba(255, 159, 10, 0.6)', 1, [3, 3]);
        }
      });
      // Marks
      m.marks.forEach((k) => {
        const s = S(k);
        if (k.type === 'check') {
          c.save();
          c.translate(s.x, s.y);
          c.rotate(Math.PI / 4);
          c.fillStyle = COLORS.check;
          c.strokeStyle = COLORS.outline;
          c.lineWidth = 1.5;
          c.fillRect(-4, -4, 8, 8);
          c.strokeRect(-4, -4, 8, 8);
          c.restore();
        } else {
          this.dot(c, s, COLORS.annulus, 5);
          if (k.label) this.label(c, k.label, { x: s.x + 8, y: s.y - 7 }, COLORS.annulus);
        }
      });

      if (m.core) this.cross(c, S(m.core), COLORS.core, 9);
    }

    // The magnifier: a circle centred on the cursor showing the image (at
    // full resolution, with the display filters) and the marks, magnified.
    // Clicks land at its centre, where the crosshair is.
    drawLoupe(c) {
      const q = this.cursor;
      if (!loupe.on || !q || (this.drag && this.drag.moved)) return;
      const R = Math.max(50, Math.min(110, this.w / 5, this.h / 5));
      const L = Math.min(this.scale * loupe.mag, 200);
      const ci = this.toImage(q.x, q.y);
      const S = (p) => ({ x: q.x + (p.x - ci.x) * L, y: q.y + (p.y - ci.y) * L });

      c.save();
      c.beginPath();
      c.arc(q.x, q.y, R, 0, 2 * Math.PI);
      c.clip();
      c.fillStyle = '#15171a';
      c.fillRect(q.x - R, q.y - R, 2 * R, 2 * R);
      const f = this.imgCanvas.style.filter;
      if (f && 'filter' in c) c.filter = f;
      c.imageSmoothingEnabled = L < 3;
      c.drawImage(this.img, q.x - ci.x * L, q.y - ci.y * L,
        this.img.naturalWidth * L, this.img.naturalHeight * L);
      if ('filter' in c) c.filter = 'none';
      this.drawMarks(c, S);

      // Crosshair, with a gap at the centre so the target pixel stays visible.
      const g = 4, a = 14;
      [[-1, 0], [1, 0], [0, -1], [0, 1]].forEach(([dx, dy]) => {
        const p0 = { x: q.x + dx * g, y: q.y + dy * g };
        const p1 = { x: q.x + dx * (g + a), y: q.y + dy * (g + a) };
        c.lineCap = 'butt';
        c.strokeStyle = 'rgba(0, 0, 0, 0.8)'; c.lineWidth = 3;
        c.beginPath(); c.moveTo(p0.x, p0.y); c.lineTo(p1.x, p1.y); c.stroke();
        c.strokeStyle = '#ffffff'; c.lineWidth = 1;
        c.beginPath(); c.moveTo(p0.x, p0.y); c.lineTo(p1.x, p1.y); c.stroke();
      });
      c.restore();

      // Rim and magnification.
      c.beginPath();
      c.arc(q.x, q.y, R, 0, 2 * Math.PI);
      c.strokeStyle = 'rgba(0, 0, 0, 0.75)'; c.lineWidth = 4; c.stroke();
      c.strokeStyle = 'rgba(255, 255, 255, 0.9)'; c.lineWidth = 1.5; c.stroke();
      c.font = '12px system-ui, sans-serif';
      c.textAlign = 'center';
      this.label(c, loupe.mag + '\u00d7', { x: q.x, y: q.y + R - 8 }, '#ffffff');
      c.textAlign = 'start';
    }

    updateInfo() {
      if (!this.info) return;
      if (!this.img) { this.info.textContent = 'No image loaded'; return; }
      let txt = Math.round(this.scale * 100) + '%';
      if (this.cursor) {
        const p = this.toImage(this.cursor.x, this.cursor.y);
        txt += '  ·  x ' + Math.round(p.x) + ', y ' + Math.round(p.y);
      }
      this.info.textContent = txt;
    }

    // Data -----------------------------------------------------------------
    loadImage(src) {
      const img = new Image();
      img.onload = () => {
        this.img = img;
        this.needsFit = true;
        this.userMoved = false;
        this.fit();
        Shiny.setInputValue(this.id + '_image',
          { src: src, width: img.naturalWidth, height: img.naturalHeight },
          { priority: 'event' });
      };
      img.onerror = () => {
        this.img = null;
        this.draw();
        if (this.info) this.info.textContent = 'Could not load image';
        Shiny.setInputValue(this.id + '_image_error', { src: src }, { priority: 'event' });
      };
      img.src = src;
    }

    clearImage() {
      this.img = null;
      this.draw();
    }

    setMarks(m) {
      const pt = (p) => (p && typeof p.x === 'number' ? p : null);
      const arr = (a) => (Array.isArray(a) ? a : []);
      const scale = m.scale || {};
      this.marks = {
        core: pt(m.core),
        transects: arr(m.transects).map((t) => Object.assign({}, t, { points: arr(t.points) })),
        marks: arr(m.marks),
        lines: arr(m.lines).map((l) => Object.assign({}, l, { points: arr(l.points) })),
        scale: { points: arr(scale.points), label: scale.label || '' }
      };
      this.drawOverlay();
    }

    // Change tool in the browser at once (so clicks straight after a
    // shortcut use the new tool), and update the radio input for R.
    selectMode(mode) {
      this.setMode(mode);
      if (!this.modeInput) return;
      const radio = document.querySelector(
        'input[name="' + this.modeInput + '"][value="' + mode + '"]');
      if (radio && !radio.checked) {
        radio.checked = true;
        radio.dispatchEvent(new Event('change', { bubbles: true }));
      }
    }

    setMode(mode) {
      this.mode = mode;
      this.el.dataset.mode = mode;
      this.drawOverlay();
    }

    setFilter(f) {
      const parts = [
        'brightness(' + (f.brightness / 100) + ')',
        'contrast(' + (f.contrast / 100) + ')'
      ];
      if (f.invert) parts.push('invert(1)');
      if (f.grayscale) parts.push('grayscale(1)');
      this.imgCanvas.style.filter = parts.join(' ');
    }

    // Events ---------------------------------------------------------------
    pos(e) {
      const r = this.el.getBoundingClientRect();
      return { x: e.clientX - r.left, y: e.clientY - r.top };
    }

    send(e, action) {
      if (!this.img) return;
      const s = this.pos(e);
      const p = this.toImage(s.x, s.y);
      if (action === 'add' &&
          (p.x < 0 || p.y < 0 || p.x > this.img.naturalWidth || p.y > this.img.naturalHeight)) {
        return;
      }
      Shiny.setInputValue(this.id + '_click',
        { x: p.x, y: p.y, action: action, mode: this.mode, tol: 12 / this.scale },
        { priority: 'event' });
    }

    bind() {
      const el = this.el;

      el.addEventListener('mousedown', (e) => {
        if (e.button !== 0) return;
        const p = this.pos(e);
        this.drag = { x0: p.x, y0: p.y, tx0: this.tx, ty0: this.ty, moved: false, shift: e.shiftKey };
        // Take keyboard focus from any tool button or field, so shortcuts work.
        el.focus({ preventScroll: true });
        el.classList.add('pn-dragging');
        e.preventDefault();
      });

      window.addEventListener('mousemove', (e) => {
        if (!this.drag) return;
        const p = this.pos(e);
        const dx = p.x - this.drag.x0, dy = p.y - this.drag.y0;
        if (!this.drag.moved && Math.hypot(dx, dy) > 4) this.drag.moved = true;
        if (this.drag.moved) {
          this.userMoved = true;
          this.tx = this.drag.tx0 + dx;
          this.ty = this.drag.ty0 + dy;
          this.draw();
        }
      });

      window.addEventListener('mouseup', (e) => {
        if (!this.drag) return;
        const d = this.drag;
        this.drag = null;
        el.classList.remove('pn-dragging');
        if (d.moved) return;
        if (d.shift) this.send(e, 'remove');
        else if (this.mode !== 'pan') this.send(e, 'add');
      });

      el.addEventListener('mousemove', (e) => {
        this.cursor = this.pos(e);
        this.updateInfo();
        if (loupe.on || this.mode === 'transect' || this.mode === 'measure') {
          // At most one redraw per frame.
          if (!this.frame) {
            this.frame = requestAnimationFrame(() => { this.frame = null; this.drawOverlay(); });
          }
        }
      });
      el.addEventListener('mouseleave', () => {
        this.cursor = null;
        this.updateInfo();
        this.drawOverlay();
      });

      el.addEventListener('contextmenu', (e) => {
        e.preventDefault();
        this.send(e, 'remove');
      });

      el.addEventListener('wheel', (e) => {
        e.preventDefault();
        // Shift + wheel changes the magnifier (some systems turn shift +
        // wheel into sideways scrolling, so take either direction).
        if (loupe.on && e.shiftKey) {
          const d = e.deltaY || e.deltaX;
          if (!d) return;
          const now = Date.now();
          if (now - (this.lastMag || 0) < 120) return;
          this.lastMag = now;
          const i = LOUPE_MAGS.indexOf(loupe.mag);
          loupe.mag = LOUPE_MAGS[Math.max(0, Math.min(LOUPE_MAGS.length - 1, i + (d < 0 ? 1 : -1)))];
          this.drawOverlay();
          return;
        }
        const p = this.pos(e);
        const dy = e.deltaMode === 1 ? e.deltaY * 16 : e.deltaY;
        this.userMoved = true;
        this.zoomAt(p.x, p.y, Math.exp(-dy * 0.0015));
      }, { passive: false });
    }
  }

  // Keyboard shortcuts (ignored while typing in a text field) ---------------
  const TEXT_TYPES = ['text', 'number', 'search', 'email', 'password', 'tel', 'url', 'date'];
  function isTyping(t) {
    if (!t) return false;
    if (t.isContentEditable || t.tagName === 'TEXTAREA' || t.tagName === 'SELECT') return true;
    return t.tagName === 'INPUT' && TEXT_TYPES.includes((t.type || 'text').toLowerCase());
  }

  document.addEventListener('keydown', (e) => {
    const t = e.target;
    if (isTyping(t)) return;
    // Let focused buttons and radios handle their own activation and arrows.
    if (t && (t.tagName === 'BUTTON' || t.tagName === 'A') && (e.key === 'Enter' || e.key === ' ')) return;
    if (t && t.type === 'radio' && e.key.startsWith('Arrow')) return;
    // Shortcuts go to the viewer on the tab being shown.
    const v = Object.values(viewers).find((w) => w.el.offsetParent !== null);
    if (!v) return;
    const mod = e.ctrlKey || e.metaKey;
    if (mod && e.key.toLowerCase() !== 'z') return;
    if (e.altKey) return;

    const MODE_KEYS = { p: 'pan', s: 'scale', c: 'core', t: 'transect', a: 'annulus', k: 'check',
                        m: 'measure' };
    const allowed = (mode) => !v.modes.length || v.modes.includes(mode);
    if (!mod && MODE_KEYS[e.key] && allowed(MODE_KEYS[e.key])) {
      v.selectMode(MODE_KEYS[e.key]); return;
    }
    if (!mod && e.key === 'n' && allowed('transect')) v.selectMode('transect');
    // Finishing a transect moves straight on to marking annuli.
    if (!mod && (e.key === 'Enter' || e.key === 'Escape') && v.mode === 'transect') {
      v.selectMode('annulus');
    }
    if (e.key === 'f') { v.userMoved = false; v.fit(); return; }
    if (!mod && e.key === 'l') { setLoupe(!loupe.on); return; }
    if (e.key === '+' || e.key === '=') { v.zoomAt(v.w / 2, v.h / 2, 1.25); return; }
    if (e.key === '-' || e.key === '_') { v.zoomAt(v.w / 2, v.h / 2, 0.8); return; }
    if (['ArrowLeft', 'ArrowRight'].includes(e.key)) e.preventDefault();
    Shiny.setInputValue(v.id + '_key', { key: e.key, mod: mod }, { priority: 'event' });
  });

  // Messages from R ------------------------------------------------------
  function handle(msg) {
    const v = viewers[msg.id];
    if (!v) {
      (pending[msg.id] = pending[msg.id] || []).push(msg);
      return;
    }
    switch (msg.type) {
      case 'image': msg.src ? v.loadImage(msg.src) : v.clearImage(); break;
      case 'marks': v.setMarks(msg.marks || {}); break;
      case 'mode': v.setMode(msg.mode); break;
      case 'filter': v.setFilter(msg.filter); break;
      case 'fit': v.userMoved = false; v.fit(); break;
      case 'zoom': v.zoomAt(v.w / 2, v.h / 2, msg.factor); break;
    }
  }

  // Keep each viewer's tool in step with its mode radio buttons.
  document.addEventListener('change', (e) => {
    const t = e.target;
    if (!t || t.type !== 'radio') return;
    Object.values(viewers).forEach((v) => {
      if (v.modeInput && t.name === v.modeInput && t.checked) v.setMode(t.value);
    });
  });

  // Magnifier buttons on the viewer toolbars.
  document.addEventListener('click', (e) => {
    const b = e.target.closest && e.target.closest('.pn-loupe-btn');
    if (b) setLoupe(!loupe.on);
  });

  function init() {
    document.querySelectorAll('.pn-viewer').forEach((el) => {
      if (viewers[el.id]) return;
      viewers[el.id] = new OtolithViewer(el);
      el.classList.toggle('pn-loupe-on', loupe.on);
      (pending[el.id] || []).forEach(handle);
      delete pending[el.id];
    });
  }

  if (window.Shiny) {
    Shiny.addCustomMessageHandler('pn-viewer', handle);
    // Quit: show at once that it is closing. The server sends 'pn-quit' and
    // then stops; on some computers (Windows) it can stop before that message
    // arrives, so a dropped connection after Quit means the same thing.
    let quitting = false;
    const showClosed = (msg) => {
      document.body.innerHTML =
        '<div style="font-family: system-ui, sans-serif; text-align: center; margin-top: 20vh;">' +
        '<h2>protonibea has closed</h2>' +
        '<p style="color: #6c757d;">All your work is saved. You can close this tab.</p></div>';
      setTimeout(() => window.close(), 300);
    };
    document.addEventListener('click', (e) => {
      const btn = e.target.closest && e.target.closest('#quit');
      if (!btn || quitting) return;
      quitting = true;
      // Let Shiny's own click handler send the input first.
      setTimeout(() => {
        btn.disabled = true;
        btn.textContent = 'Closing\u2026';
      }, 0);
    });
    Shiny.addCustomMessageHandler('pn-quit', showClosed);
    Shiny.addCustomMessageHandler('pn-quit-failed', (msg) => {
      quitting = false;
      const btn = document.getElementById('quit');
      if (btn) { btn.disabled = false; btn.textContent = 'Quit'; }
    });
    $(document).on('shiny:disconnected', () => { if (quitting) showClosed(); });
    Shiny.addCustomMessageHandler('pn-disable', (msg) => {
      const el = document.getElementById(msg.id);
      if (el) el.disabled = !!msg.disabled;
    });
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', init);
  else init();
})();
