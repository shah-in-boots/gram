// The 3D map. R sends the shell once; after that only what changed is sent, as
// a patch. Turning, cutting away and choosing places happen here, on the
// graphics hardware, and nothing is asked of R while they do.
HTMLWidgets.widget({
  name: "gram_map",
  type: "output",
  factory: function (el, width, height) {
    var view = null;
    return {
      renderValue: function (x) {
        // a map drawn again keeps the reader's view; another map does not
        var from = view && view.mapId === x.map_id ? view.camera() : null;
        if (view) view.dispose();
        view = new GramMap(el, x, from);
        el.gramMap = view;
        // what was sent while the browser was still busy drawing
        var late = el.gramMapLate || [];
        el.gramMapLate = [];
        late.forEach(function (m) { if (m.map_id === x.map_id) view.patch(m.patch); });
      },
      resize: function () { if (view) view.resize(); }
    };
  }
});

if (window.HTMLWidgets && HTMLWidgets.shinyMode) {
  Shiny.addCustomMessageHandler("gram-map", function (message) {
    var el = document.getElementById(message.id);
    if (!el) return;
    if (el.gramMap && el.gramMap.mapId === message.map_id) el.gramMap.patch(message.patch);
    else (el.gramMapLate = el.gramMapLate || []).push(message);
  });
}

// Where the reader looks from: how far to the patient's left, head and front
var GRAM_MAP_VIEWS = {
  AP: [0, 0, 1], PA: [0, 0, -1],
  LAO: [Math.SQRT1_2, 0, Math.SQRT1_2], RAO: [-0.5, 0, Math.sqrt(0.75)],
  LL: [1, 0, 0], RL: [-1, 0, 0], SUP: [0, 1, 0], INF: [0, -1, 0]
};
var GRAM_MAP_VIEW_NAMES = {
  AP: "From the front", PA: "From behind", LAO: "Left anterior oblique, 45 degrees",
  RAO: "Right anterior oblique, 30 degrees", LL: "From the left",
  RL: "From the right", SUP: "From above", INF: "From below"
};

function GramMap(el, x, from) {
  var T = window.GRAM3, self = this;
  this.el = el; this.x = x; this.mapId = x.map_id;
  el.classList.add("gram-map");
  el.innerHTML = "";
  try {
    this.renderer = new T.WebGLRenderer({
      antialias: true, alpha: true, preserveDrawingBuffer: true
    });
  } catch (error) {
    el.textContent = "This browser cannot draw in 3D (WebGL is off).";
    this.dead = true;
    return;
  }
  this.renderer.localClippingEnabled = true;
  this.renderer.setPixelRatio(window.devicePixelRatio || 1);
  el.appendChild(this.renderer.domElement);
  this.over = document.createElement("canvas");
  this.over.className = "gram-map-over";
  el.appendChild(this.over);

  this.scene = new T.Scene();
  this.eye = new T.OrthographicCamera(-1, 1, 1, -1, 0, 10);
  this.scene.add(this.eye);
  // the light travels with the reader, so no side is ever dark
  var lamp = new T.DirectionalLight(0xffffff, 1.6);
  lamp.position.set(0.3, 0.5, 1);
  this.eye.add(lamp);
  this.scene.add(new T.AmbientLight(0xffffff, 1.7));

  this.buildShell();
  this.cutPlane = new T.Plane(new T.Vector3(0, 0, -1), 1e6);
  this.mode = "look";
  this.draft = [];
  this.buildTools();
  this.buildControls();
  this.setPoints(); this.setLesions(); this.setLabels(); this.setSelected();
  this.listen();
  this.resize();
  if (from) this.setCamera(from); else this.look("AP");
}

GramMap.prototype.buildShell = function () {
  var T = window.GRAM3, x = this.x;
  this.position = new Float32Array(x.vertices);
  this.count = this.position.length / 3;
  var geometry = new T.BufferGeometry();
  geometry.setAttribute("position", new T.BufferAttribute(this.position, 3));
  geometry.setIndex(new T.BufferAttribute(new Uint32Array(x.faces), 1));
  geometry.setAttribute("color",
    new T.BufferAttribute(new Float32Array(this.count * 3), 3));
  geometry.computeVertexNormals();
  geometry.computeBoundingSphere();
  this.center = geometry.boundingSphere.center.clone();
  this.radius = geometry.boundingSphere.radius || 1;
  this.geometry = geometry;
  this.material = new T.MeshPhongMaterial({
    vertexColors: true, side: T.DoubleSide, shininess: 12, specular: 0x222222
  });
  this.shell = new T.Mesh(geometry, this.material);
  this.scene.add(this.shell);
  this.paint();
};

// Colours are worked out here from the values, so new limits need no new data
GramMap.prototype.color = function (value, limits) {
  var ramp = this.x.ramp;
  if (value === null || value === undefined || !isFinite(value)) return this.x.blank;
  var share = (value - limits[0]) / (limits[1] - limits[0]);
  share = Math.min(1, Math.max(0, share)) * (ramp.length - 1);
  var at = Math.min(ramp.length - 2, Math.floor(share)), rest = share - at;
  return [0, 1, 2].map(function (k) {
    return ramp[at][k] + rest * (ramp[at + 1][k] - ramp[at][k]);
  });
};
GramMap.prototype.paint = function () {
  var T = window.GRAM3, attribute = this.geometry.getAttribute("color");
  var mix = new T.Color(), values = this.x.values || [];
  for (var i = 0; i < this.count; i++) {
    var c = this.color(values[i], this.x.limits);
    mix.setRGB(c[0] / 255, c[1] / 255, c[2] / 255, "srgb");
    attribute.setXYZ(i, mix.r, mix.g, mix.b);
  }
  attribute.needsUpdate = true;
};

GramMap.prototype.dots = function (name, positions, size, fill, line, visible) {
  var T = window.GRAM3;
  if (this[name]) {
    this.scene.remove(this[name]);
    this[name].geometry.dispose(); this[name].material.dispose();
    this[name] = null;
  }
  if (!positions.length) return;
  var disc = document.createElement("canvas"), g = disc.getContext("2d");
  disc.width = disc.height = 64;
  g.beginPath(); g.arc(32, 32, 26, 0, 7);
  if (fill) { g.fillStyle = fill; g.fill(); }
  g.lineWidth = fill ? 7 : 11; g.strokeStyle = line; g.stroke();
  var geometry = new T.BufferGeometry();
  geometry.setAttribute("position",
    new T.BufferAttribute(new Float32Array(positions), 3));
  this[name] = new T.Points(geometry, new T.PointsMaterial({
    size: size * this.renderer.getPixelRatio(), sizeAttenuation: false,
    map: new T.CanvasTexture(disc), alphaTest: 0.4, transparent: true,
    clippingPlanes: this.cutPlane ? [this.cutPlane] : []
  }));
  this[name].visible = visible !== false;
  this.scene.add(this[name]);
};
GramMap.prototype.setPoints = function () {
  var x = this.x, used = [], left = [];
  for (var i = 0; i < x.points.id.length; i++) {
    var to = x.points.accepted[i] ? used : left;
    to.push(x.points.at[3 * i], x.points.at[3 * i + 1], x.points.at[3 * i + 2]);
  }
  // thousands of points at full size would hide the surface
  var size = x.points.id.length > 1500 ? 6 : 10;
  this.dots("usedDots", used, size, "#ffffff", "#2a2520");
  this.dots("leftDots", left, size * 0.85, "#8d867b", "#2a2520", x.rejected);
  this.showPoints();
};
// Without points the map is easier to read on a slide
GramMap.prototype.showPoints = function () {
  if (this.usedDots) this.usedDots.visible = !this.bare;
  if (this.leftDots) this.leftDots.visible = !this.bare && !!this.x.rejected;
  if (this.selectedDot) this.selectedDot.visible = !this.bare;
};
GramMap.prototype.setLesions = function () {
  this.dots("lesionDots", this.x.lesions, 11, "#7a1f1f", "#4a0f0f", this.x.show_lesions);
};
GramMap.prototype.setSelected = function () {
  var at = this.x.points.id.indexOf(this.x.selected);
  this.dots("selectedDot", at < 0 ? [] :
    this.x.points.at.slice(3 * at, 3 * at + 3), 24, null, "#111111");
  if (this.selectedDot) this.selectedDot.material.depthTest = false;
  this.showPoints();
};

// labels and the draft of a new one -------------------------------------

GramMap.prototype.vertex = function (i) {
  var T = window.GRAM3, p = this.position;
  return new T.Vector3(p[3 * i], p[3 * i + 1], p[3 * i + 2]);
};
// A little off the wall, so that a line does not sink into it
GramMap.prototype.lifted = function (i, share) {
  var n = this.geometry.getAttribute("normal"), v = this.vertex(i);
  var out = v.clone().sub(this.center);
  var side = n.getX(i) * out.x + n.getY(i) * out.y + n.getZ(i) * out.z < 0 ? -1 : 1;
  var by = side * share * this.radius;
  v.x += by * n.getX(i); v.y += by * n.getY(i); v.z += by * n.getZ(i);
  return v;
};
GramMap.prototype.marking = function (kind, vertices, color, closed) {
  var T = window.GRAM3, made = [], self = this;
  if (kind === "region") {
    var inside = new Uint8Array(this.count), index = [], f = this.x.faces;
    vertices.forEach(function (i) { inside[i] = 1; });
    for (var k = 0; k < f.length; k += 3) {
      if (inside[f[k]] && inside[f[k + 1]] && inside[f[k + 2]]) index.push(f[k], f[k + 1], f[k + 2]);
    }
    if (index.length) {
      var geometry = new T.BufferGeometry();
      geometry.setAttribute("position", this.geometry.getAttribute("position"));
      geometry.setIndex(new T.BufferAttribute(new Uint32Array(index), 1));
      made.push(new T.Mesh(geometry, new T.MeshBasicMaterial({
        color: color, transparent: true, opacity: 0.45, side: T.DoubleSide,
        depthWrite: false, polygonOffset: true, polygonOffsetFactor: -2,
        polygonOffsetUnits: -2, clippingPlanes: [this.cutPlane]
      })));
    }
  } else if (kind === "ring" && vertices.length > 1) {
    var line = [];
    vertices.concat(closed ? [vertices[0]] : []).forEach(function (i) {
      var v = self.lifted(i, 0.008); line.push(v.x, v.y, v.z);
    });
    var path = new T.LineGeometry();
    path.setPositions(line);
    // a white edge keeps the line apart from a surface of the same colour
    [["#ffffff", 8], [color, 4]].forEach(function (stroke, order) {
      var ink = new T.LineMaterial({
        color: stroke[0], linewidth: stroke[1], clippingPlanes: [self.cutPlane],
        // the second line lies exactly on the first, which must not hide it
        depthWrite: order > 0
      });
      ink.resolution.set(el_width(self.el), el_height(self.el));
      var drawn = new T.Line2(path, ink);
      drawn.renderOrder = order + 1;
      made.push(drawn);
    });
  }
  made.forEach(function (thing) { self.scene.add(thing); });
  return made;
};
GramMap.prototype.drop = function (things) {
  var self = this;
  (things || []).forEach(function (thing) {
    self.scene.remove(thing);
    thing.geometry.dispose(); thing.material.dispose();
  });
};
var GRAM_MAP_INKS = ["#0b7a75", "#8a2f8f", "#b3541e", "#1f5fa8", "#5b7a12", "#a3264a"];
GramMap.prototype.setLabels = function () {
  var self = this;
  this.drop(this.labelThings);
  this.labelThings = [];
  (this.x.labels || []).forEach(function (label, i) {
    label.ink = GRAM_MAP_INKS[i % GRAM_MAP_INKS.length];
    // the text hangs on the vertex nearest the middle of what it names
    var middle = new window.GRAM3.Vector3();
    label.vertices.forEach(function (v) { middle.add(self.vertex(v)); });
    middle.divideScalar(label.vertices.length);
    var best = Infinity;
    label.vertices.forEach(function (v) {
      var d = self.vertex(v).distanceToSquared(middle);
      if (d < best) { best = d; label.anchor = v; }
    });
    self.labelThings = self.labelThings.concat(
      self.marking(label.kind, label.vertices, label.ink, true));
  });
};
GramMap.prototype.setDraft = function (vertices, quiet) {
  this.draft = vertices;
  this.drop(this.draftThings);
  this.draftThings = this.marking(this.mode, vertices, "#111111", false);
  var places = [], self = this;
  if (this.mode !== "region") vertices.forEach(function (i) {
    var v = self.lifted(i, 0.01); places.push(v.x, v.y, v.z);
  });
  this.dots("draftDots", places, 12, "#ffd34d", "#111111");
  this.say();
  if (!quiet) this.tell("draft", { kind: this.mode, vertices: vertices });
  this.draw();
};
GramMap.prototype.setMode = function (mode) {
  var T = window.GRAM3;
  this.mode = mode;
  // drawing takes the left button, so turning moves to the right one
  this.controls.mouseButtons.LEFT = mode === "region" ? null : T.MOUSE.ROTATE;
  this.controls.mouseButtons.RIGHT = mode === "region" ? T.MOUSE.ROTATE : T.MOUSE.PAN;
  this.renderer.domElement.style.cursor = mode === "look" ? "grab" : "crosshair";
  this.setDraft([]);
};
GramMap.prototype.say = function () {
  var n = this.draft.length, words = {
    look: "",
    spot: n ? "Click elsewhere to move it." : "Click the place to name.",
    ring: n < 3 ? "Click at least three places around the ring, in order." :
      n + " places. Click on, or save to close the ring. Backspace takes one back.",
    region: (n ? "Draw again to add, or hold Shift to take away." :
      "Draw around the region.") + " Turn with the right button."
  }[this.mode];
  this.hint.textContent = words;
  this.hint.style.display = words ? "block" : "none";
};

// looking ----------------------------------------------------------------

GramMap.prototype.buildControls = function () {
  var T = window.GRAM3, self = this;
  this.controls = new T.TrackballControls(this.eye, this.renderer.domElement);
  this.controls.staticMoving = true;
  this.controls.rotateSpeed = 3; this.controls.zoomSpeed = 1.1; this.controls.panSpeed = 0.6;
  this.controls.keys = ["", "", ""];
  this.controls.addEventListener("change", function () { self.draw(); });
  // the controls work only while asked to, so a still map costs nothing
  var turning = false, step = function () {
    if (self.dead) return;
    self.controls.update();
    if (turning) requestAnimationFrame(step);
  };
  this.controls.addEventListener("start", function () {
    if (!turning) { turning = true; requestAnimationFrame(step); }
  });
  this.controls.addEventListener("end", function () { turning = false; requestAnimationFrame(step); });
};
GramMap.prototype.look = function (name) {
  var T = window.GRAM3, toward = GRAM_MAP_VIEWS[name], far = this.radius * 4, a = this.x.axes;
  // from the patient's directions into the map's own axes
  var turned = function (w) {
    return [0, 1, 2].map(function (k) { return w[0] * a[k] + w[1] * a[3 + k] + w[2] * a[6 + k]; });
  };
  var v = turned(toward);
  this.controls.target.copy(this.center);
  this.eye.position.set(
    this.center.x + far * v[0], this.center.y + far * v[1], this.center.z + far * v[2]);
  // from above or below, the front of the chest is at the bottom or the top
  this.eye.up.fromArray(turned([0, toward[1] ? 0 : 1, toward[1] ? -toward[1] : 0]));
  this.eye.zoom = 1;
  this.eye.lookAt(this.center);
  this.eye.updateProjectionMatrix();
  this.controls.update();
  this.draw();
};
// The present view as the patient's left, head and front, taking it to be AP:
// left is to the right of the screen, the head is up, the front faces the reader
GramMap.prototype.axesHere = function () {
  var T = window.GRAM3, x = new T.Vector3(), y = new T.Vector3(), z = new T.Vector3();
  this.eye.updateMatrixWorld();
  this.eye.matrixWorld.extractBasis(x, y, z);
  return [].concat(x.toArray(), y.toArray(), z.toArray());
};
GramMap.prototype.camera = function () {
  if (this.dead) return null;
  return {
    position: this.eye.position.toArray(), up: this.eye.up.toArray(),
    target: this.controls.target.toArray(), zoom: this.eye.zoom,
    cut: this.cutShare || 0, clear: this.clearShare || 0, bare: !!this.bare
  };
};
GramMap.prototype.setCamera = function (c) {
  this.eye.position.fromArray(c.position); this.eye.up.fromArray(c.up);
  this.controls.target.fromArray(c.target); this.eye.zoom = c.zoom;
  this.eye.lookAt(this.controls.target); this.eye.updateProjectionMatrix();
  this.setCut(c.cut); this.setClear(c.clear); this.setBare(c.bare);
  this.controls.update(); this.draw();
};
// Take away what is nearest the reader, to look inside
GramMap.prototype.setCut = function (share) {
  this.cutShare = share; this.cutInput.value = 100 * share;
  this.material.clippingPlanes = share > 0 ? [this.cutPlane] : [];
  this.material.needsUpdate = true;
  this.draw();
};
GramMap.prototype.setClear = function (share) {
  this.clearShare = share; this.clearInput.value = 100 * share;
  this.material.transparent = share > 0;
  this.material.opacity = 1 - share;
  this.material.depthWrite = share < 0.05;
  this.material.needsUpdate = true;
  this.draw();
};
GramMap.prototype.setBare = function (bare) {
  this.bare = bare; this.pointsBox.checked = !bare;
  this.showPoints(); this.draw();
};
function el_width(el) { return Math.max(1, el.clientWidth); }
function el_height(el) { return Math.max(1, el.clientHeight); }
GramMap.prototype.resize = function () {
  if (this.dead) return;
  var w = el_width(this.el), h = el_height(this.el), r = this.renderer.getPixelRatio();
  this.renderer.setSize(w, h);
  this.over.width = w * r; this.over.height = h * r;
  this.over.style.width = w + "px"; this.over.style.height = h + "px";
  var half = this.radius * 1.12, wide = w / h;
  if (wide < 1) half = half / wide;
  this.eye.left = -half * wide; this.eye.right = half * wide;
  this.eye.top = half; this.eye.bottom = -half;
  this.eye.near = 0.01; this.eye.far = this.radius * 8;
  this.eye.updateProjectionMatrix();
  this.controls.handleResize();
  (this.labelThings || []).concat(this.draftThings || []).forEach(function (thing) {
    if (thing.material.resolution) thing.material.resolution.set(w, h);
  });
  this.draw();
};
GramMap.prototype.draw = function () {
  var self = this;
  if (this.waiting || this.dead) return;
  this.waiting = true;
  requestAnimationFrame(function () { self.waiting = false; self.drawNow(); });
};
GramMap.prototype.drawNow = function () {
  if (this.dead) return;
  var T = window.GRAM3, toward = new T.Vector3();
  this.eye.updateMatrixWorld();
  this.eye.getWorldDirection(toward);
  // keep what lies beyond the plane
  var depth = this.cutShare > 0 ? -this.radius + 2 * this.radius * this.cutShare : -1e5;
  this.cutPlane.setFromNormalAndCoplanarPoint(
    toward, this.center.clone().addScaledVector(toward, depth));
  this.renderer.render(this.scene, this.eye);
  this.drawOver(this.over.getContext("2d"), this.renderer.getPixelRatio());
};

// Text, scale and lasso, on a flat canvas over the map. A saved picture uses
// the same drawing.
GramMap.prototype.onScreen = function (v) {
  var p = v.clone().project(this.eye);
  return [(p.x + 1) / 2 * el_width(this.el), (1 - p.y) / 2 * el_height(this.el)];
};
GramMap.prototype.drawOver = function (g, ratio) {
  var T = window.GRAM3, self = this, w = el_width(this.el), h = el_height(this.el);
  g.setTransform(ratio, 0, 0, ratio, 0, 0);
  g.clearRect(0, 0, w, h);
  g.font = "600 13px system-ui, sans-serif"; g.textBaseline = "middle";
  var toward = new T.Vector3(); this.eye.getWorldDirection(toward);
  var middle = this.onScreen(this.center), taken = [];
  (this.x.labels || []).forEach(function (label) {
    var v = self.lifted(label.anchor, 0.01), at = self.onScreen(v);
    var out = self.lifted(label.anchor, 0.02).sub(v);
    // behind the heart, or cut away: still named, but faintly
    var near = out.dot(toward) < 0.0001 && self.cutPlane.distanceToPoint(v) >= 0;
    var right = at[0] >= middle[0], long = g.measureText(label.name).width;
    var x0 = Math.min(Math.max(at[0] + (right ? 26 : -26 - long), 6), w - long - (self.x.title ? 84 : 6));
    var y0 = Math.min(Math.max(at[1] - 16, 44), h - 14);
    // names that would lie on each other are moved apart
    for (var tries = 0; tries < 12 && taken.some(function (b) {
      return x0 < b[0] + b[2] + 8 && b[0] < x0 + long + 8 && Math.abs(y0 - b[1]) < 19;
    }); tries++) y0 += 19;
    taken.push([x0, y0, long]);
    g.globalAlpha = near ? 1 : 0.4;
    g.strokeStyle = label.ink; g.lineWidth = 1.5;
    g.beginPath(); g.moveTo(at[0], at[1]);
    g.lineTo(right ? x0 - 4 : x0 + long + 4, y0); g.stroke();
    g.beginPath(); g.arc(at[0], at[1], label.kind === "spot" ? 5 : 3, 0, 7);
    g.fillStyle = label.ink; g.fill();
    g.fillStyle = "rgba(255,255,255,.88)"; g.fillRect(x0 - 4, y0 - 9, long + 8, 18);
    g.fillStyle = label.ink; g.fillText(label.name, x0, y0);
  });
  g.globalAlpha = 1;
  if (this.x.title) this.drawScale(g, w, h);
  if (this.lasso && this.lasso.length > 1) {
    g.beginPath(); g.moveTo(this.lasso[0][0], this.lasso[0][1]);
    this.lasso.forEach(function (p) { g.lineTo(p[0], p[1]); });
    g.closePath(); g.fillStyle = "rgba(17,17,17,.12)"; g.fill();
    g.lineWidth = 1.5; g.strokeStyle = "#111"; g.stroke();
  }
};
GramMap.prototype.drawScale = function (g, w, h) {
  var x = this.x, long = Math.min(220, h * 0.5), top = (h - long) / 2, left = w - 62;
  var shade = g.createLinearGradient(0, top + long, 0, top);
  x.ramp.forEach(function (c, i) {
    shade.addColorStop(i / (x.ramp.length - 1), "rgb(" + c.join(",") + ")");
  });
  g.fillStyle = shade; g.fillRect(left, top, 13, long);
  g.fillStyle = "#2a2520"; g.font = "12px system-ui, sans-serif"; g.textBaseline = "middle";
  for (var i = 0; i <= 4; i++) {
    var value = x.limits[0] + (x.limits[1] - x.limits[0]) * i / 4;
    g.fillText(String(+value.toPrecision(3)), left + 18, top + long * (1 - i / 4));
  }
  g.save(); g.translate(left - 10, top + long / 2); g.rotate(-Math.PI / 2);
  g.textAlign = "center"; g.fillText(x.title, 0, 0); g.restore();
};
// The picture alone, at twice the size on screen and on white, for a slide
GramMap.prototype.picture = function () {
  var w = el_width(this.el), h = el_height(this.el), before = this.renderer.getPixelRatio();
  var scale = Math.max(2, before), self = this;
  var sized = [this.usedDots, this.leftDots, this.lesionDots, this.selectedDot, this.draftDots]
    .filter(Boolean);
  var resize = function (by) { sized.forEach(function (d) { d.material.size *= by; }); };
  this.renderer.setPixelRatio(scale); this.renderer.setSize(w, h);
  resize(scale / before);
  this.renderer.render(this.scene, this.eye);
  var page = document.createElement("canvas"), g = page.getContext("2d");
  page.width = w * scale; page.height = h * scale;
  var text = document.createElement("canvas");
  text.width = page.width; text.height = page.height;
  this.drawOver(text.getContext("2d"), scale);
  g.fillStyle = "#fff"; g.fillRect(0, 0, page.width, page.height);
  g.drawImage(this.renderer.domElement, 0, 0, page.width, page.height);
  g.drawImage(text, 0, 0);
  resize(before / scale);
  this.renderer.setPixelRatio(before); this.renderer.setSize(w, h);
  this.drawNow();
  return page;
};

GramMap.prototype.buildTools = function () {
  var self = this, bar = document.createElement("div");
  bar.className = "gram-map-tools";
  var button = function (text, title, act) {
    var b = document.createElement("button");
    b.type = "button"; b.textContent = text; b.title = title;
    b.addEventListener("click", act); bar.appendChild(b);
  };
  Object.keys(GRAM_MAP_VIEWS).forEach(function (name) {
    button(name, GRAM_MAP_VIEW_NAMES[name], function () { self.look(name); });
  });
  var slider = function (text, title, most, act) {
    var label = document.createElement("label"), input = document.createElement("input");
    label.title = title; label.appendChild(document.createTextNode(text));
    input.type = "range"; input.min = 0; input.max = most; input.value = 0;
    input.addEventListener("input", function () { act(input.value / 100); });
    label.appendChild(input); bar.appendChild(label);
    return input;
  };
  this.cutInput = slider("Cut away", "Take away the side facing you, to look inside", 95,
    function (v) { self.setCut(v); });
  this.clearInput = slider("See through", "Make the shell transparent", 90,
    function (v) { self.setClear(v); });
  var dots = document.createElement("label"), box = document.createElement("input");
  dots.title = "Show the mapping points"; box.type = "checkbox"; box.checked = true;
  box.addEventListener("change", function () { self.setBare(!box.checked); });
  dots.appendChild(box); dots.appendChild(document.createTextNode("Points"));
  bar.appendChild(dots); this.pointsBox = box;
  button("Save picture", "Save what is shown as a PNG file", function () {
    self.picture().toBlob(function (blob) {
      var a = document.createElement("a");
      a.href = URL.createObjectURL(blob); a.download = "map.png"; a.click();
      setTimeout(function () { URL.revokeObjectURL(a.href); }, 1000);
    });
  });
  this.el.appendChild(bar);
  this.hint = document.createElement("div"); this.hint.className = "gram-map-hint";
  this.tip = document.createElement("div"); this.tip.className = "gram-map-tip";
  this.el.appendChild(this.hint); this.el.appendChild(this.tip);
};

// choosing ---------------------------------------------------------------

GramMap.prototype.tell = function (what, value) {
  if (window.Shiny && Shiny.setInputValue) {
    Shiny.setInputValue(this.el.id + "_" + what, value, { priority: "event" });
  }
};
GramMap.prototype.place = function (event) {
  var box = this.renderer.domElement.getBoundingClientRect();
  return [event.clientX - box.left, event.clientY - box.top];
};
// The shell's vertex under the pointer, on the nearest wall not cut away
GramMap.prototype.hit = function (at) {
  var T = window.GRAM3, self = this, ray = new T.Raycaster();
  ray.setFromCamera(new T.Vector2(
    2 * at[0] / el_width(this.el) - 1, 1 - 2 * at[1] / el_height(this.el)), this.eye);
  var found = ray.intersectObject(this.shell, false).filter(function (h) {
    return self.cutPlane.distanceToPoint(h.point) >= 0;
  })[0];
  if (!found) return null;
  var corners = [found.face.a, found.face.b, found.face.c], best = corners[0], least = Infinity;
  corners.forEach(function (i) {
    var d = self.vertex(i).distanceToSquared(found.point);
    if (d < least) { least = d; best = i; }
  });
  return { vertex: best, distance: found.distance };
};
GramMap.prototype.pointAt = function (at) {
  var T = window.GRAM3, x = this.x, near = [], v = new T.Vector3(), toward = new T.Vector3();
  if (this.bare) return -1;
  this.eye.getWorldDirection(toward);
  for (var i = 0; i < x.points.id.length; i++) {
    if (!x.points.accepted[i] && !x.rejected) continue;
    v.set(x.points.at[3 * i], x.points.at[3 * i + 1], x.points.at[3 * i + 2]);
    if (this.cutPlane.distanceToPoint(v) < 0) continue;
    var s = this.onScreen(v), d = Math.hypot(s[0] - at[0], s[1] - at[1]);
    if (d < 9) near.push([d, i, v.clone().sub(this.eye.position).dot(toward)]);
  }
  if (!near.length) return -1;
  // one behind the wall cannot be seen, so it cannot be meant
  if (!(this.clearShare > 0)) {
    var wall = this.hit(at), slack = this.radius * 0.03;
    if (wall) near = near.filter(function (n) { return n[2] <= wall.distance + slack; });
  }
  near.sort(function (a, b) { return a[0] - b[0]; });
  return near.length ? near[0][1] : -1;
};
// Vertices inside the drawn line, on the walls the reader can see
GramMap.prototype.enclosed = function (line) {
  var T = window.GRAM3, w = el_width(this.el), h = el_height(this.el);
  var target = new T.WebGLRenderTarget(w, h, { minFilter: T.NearestFilter, magFilter: T.NearestFilter });
  var depth = new T.MeshDepthMaterial({
    depthPacking: T.RGBADepthPacking, side: T.DoubleSide, blending: T.NoBlending,
    clippingPlanes: this.cutShare > 0 ? [this.cutPlane] : []
  });
  var only = new T.Scene(), held = this.shell.material, bytes = new Uint8Array(4 * w * h);
  this.shell.material = depth; only.add(this.shell);
  var clear = new T.Color(); this.renderer.getClearColor(clear);
  var alpha = this.renderer.getClearAlpha(), ratio = this.renderer.getPixelRatio();
  this.renderer.setClearColor(0xffffff, 1);
  this.renderer.setRenderTarget(target);
  this.renderer.clear(); this.renderer.render(only, this.eye);
  this.renderer.readRenderTargetPixels(target, 0, 0, w, h, bytes);
  this.renderer.setRenderTarget(null);
  this.renderer.setClearColor(clear, alpha);
  this.shell.material = held; this.scene.add(this.shell);
  target.dispose(); depth.dispose();

  var span = this.eye.far - this.eye.near, slack = this.radius * 0.03 / span;
  var found = [], v = new T.Vector3();
  for (var i = 0; i < this.count; i++) {
    v.set(this.position[3 * i], this.position[3 * i + 1], this.position[3 * i + 2]);
    if (this.cutPlane.distanceToPoint(v) < 0) continue;
    v.project(this.eye);
    var sx = (v.x + 1) / 2 * w, sy = (1 - v.y) / 2 * h;
    if (!inLoop(line, sx, sy)) continue;
    var px = Math.min(w - 1, Math.max(0, Math.round(sx - 0.5)));
    var py = Math.min(h - 1, Math.max(0, Math.round(h - sy - 0.5)));
    var k = 4 * (py * w + px);
    var wall = (bytes[k] + bytes[k + 1] / 256 + bytes[k + 2] / 65536 + bytes[k + 3] / 16777216) / 255;
    if ((v.z + 1) / 2 <= wall + slack) found.push(i);
  }
  return found;
};
function inLoop(line, x, y) {
  var inside = false;
  for (var i = 0, j = line.length - 1; i < line.length; j = i++) {
    var a = line[i], b = line[j];
    if ((a[1] > y) !== (b[1] > y) &&
        x < (b[0] - a[0]) * (y - a[1]) / (b[1] - a[1]) + a[0]) inside = !inside;
  }
  return inside;
}

GramMap.prototype.listen = function () {
  var self = this, face = this.renderer.domElement, down = null;
  face.tabIndex = 0;
  face.addEventListener("pointerdown", function (event) {
    down = self.place(event);
    self.tip.style.display = "none";
    if (self.mode === "region" && event.button === 0) {
      self.lasso = [down]; self.lassoTakes = event.shiftKey;
    }
  });
  face.addEventListener("pointermove", function (event) {
    var at = self.place(event);
    if (self.lasso) { self.lasso.push(at); self.draw(); return; }
    if (event.buttons) return;
    var i = self.mode === "look" ? self.pointAt(at) : -1;
    if (i < 0) { self.tip.style.display = "none"; return; }
    self.tip.textContent = self.x.points.text[i];
    self.tip.style.display = "block";
    self.tip.style.left = Math.min(at[0] + 14, el_width(self.el) - 200) + "px";
    self.tip.style.top = at[1] + 12 + "px";
  });
  face.addEventListener("pointerleave", function () { self.tip.style.display = "none"; });
  // on the window, as a line may end outside the map
  this.release = function (event) {
    if (self.lasso) {
      var line = self.lasso; self.lasso = null;
      if (line.length > 5) {
        var found = self.enclosed(line), takes = self.lassoTakes;
        var had = new Set(self.draft);
        found.forEach(function (i) { if (takes) had.delete(i); else had.add(i); });
        self.setDraft(Array.from(had));
      } else self.draw();
      down = null; return;
    }
    if (!down || event.target !== face || event.button !== 0) { down = null; return; }
    var at = self.place(event), moved = Math.hypot(at[0] - down[0], at[1] - down[1]);
    down = null;
    if (moved > 4) return;
    if (self.mode === "look") {
      var i = self.pointAt(at);
      if (i >= 0) self.tell("point", self.x.points.id[i]);
    } else if (self.mode !== "region") {
      var wall = self.hit(at);
      if (wall) self.setDraft(self.mode === "spot" ? [wall.vertex] : self.draft.concat(wall.vertex));
    }
  };
  window.addEventListener("pointerup", this.release);
  face.addEventListener("wheel", function () { requestAnimationFrame(function () { self.controls.update(); }); });
  face.addEventListener("keydown", function (event) {
    if (event.key === "Backspace" && self.mode === "ring") {
      event.preventDefault(); self.setDraft(self.draft.slice(0, -1));
    }
  });
};

GramMap.prototype.patch = function (p) {
  if (this.dead) return;
  var x = this.x, has = function (name) { return Object.prototype.hasOwnProperty.call(p, name); };
  if (has("accepted")) x.points.accepted = p.accepted;
  ["values", "limits", "title", "selected", "rejected", "show_lesions", "labels", "axes"]
    .forEach(function (name) { if (has(name)) x[name] = p[name]; });
  if (has("values") || has("limits")) this.paint();
  if (has("accepted")) this.setPoints();
  else if (has("rejected")) this.showPoints();
  if (has("show_lesions") && this.lesionDots) this.lesionDots.visible = x.show_lesions;
  if (has("selected")) this.setSelected();
  if (has("labels")) this.setLabels();
  if (has("mode")) this.setMode(p.mode);
  if (has("report")) this.tell("axes", this.axesHere());
  this.draw();
};
GramMap.prototype.dispose = function () {
  if (this.dead) return;
  this.dead = true;
  window.removeEventListener("pointerup", this.release);
  this.controls.dispose(); this.geometry.dispose(); this.material.dispose();
  this.renderer.dispose();
  // browsers allow only a few 3D pages at once
  this.renderer.forceContextLoss();
};
