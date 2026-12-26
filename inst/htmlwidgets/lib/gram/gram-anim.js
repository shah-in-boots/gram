// gram-anim.js -- compiles a tracing spec into an anime.js timeline
//
// the spec from R names selectors, durations, and order. every anime.js
// option -- easing, draw values, timeline offsets -- is chosen here, so
// the R grammar stays stable if this runtime is replaced.
//
// selectors are resolved inside the widget element, so two tracings on
// one page animate their own nodes.

(function () {
  "use strict";

  var GRAMAnim = (window.GRAMAnim = window.GRAMAnim || {});
  GRAMAnim.instances = GRAMAnim.instances || {};

  // the os-level preference collapses every duration to zero
  var reduceMotion =
    window.matchMedia &&
    window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  function dur(ms) {
    return reduceMotion ? 0 : ms;
  }

  // resolve a selector within one widget instance
  function find(el, selector) {
    return Array.prototype.slice.call(el.querySelectorAll(selector));
  }

  function verbs() {
    var A = window.anime;
    if (!A || !A.createTimeline) {
      throw new Error("gram: anime.js v4 not loaded");
    }
    return {
      animate: A.animate,
      createTimeline: A.createTimeline,
      stagger: A.stagger,
      svg: A.svg
    };
  }

  // --- chrome ----------------------------------------------------

  function buildControls(el, getInstance) {
    var bar = document.createElement("div");
    bar.className = "gram-tracing-controls";

    [
      ["back", "Back", function (tl) { getInstance().back(); }],
      ["next", "Next", function (tl) { getInstance().next(); }],
      ["pause", "Pause", function () { getInstance().halt(); }],
      ["restart", "Restart", function (tl) { getInstance().restart(); }],
      ["end", "Final frame", function (tl) { getInstance().finish(); }],
      ["present", "Full screen", function () { getInstance().present(); }]
    ].forEach(function (spec) {
      var button = document.createElement("button");
      button.type = "button";
      button.className = "gram-tracing-button";
      button.setAttribute("data-action", spec[0]);
      button.textContent = spec[1];
      button.addEventListener("click", function () {
        var instance = getInstance();
        if (instance.timeline) spec[2](instance.timeline);
      });
      bar.appendChild(button);
    });

    var step = document.createElement("span");
    step.className = "gram-tracing-step";
    step.setAttribute("aria-live", "polite");
    bar.appendChild(step);

    el.appendChild(bar);
  }

  // --- timeline --------------------------------------------------

  // hold every drawable at zero so nothing flashes before playback
  function prime(el, v) {
    var drawn = find(el, ".gram-trace, .gram-arrow, .gram-emph, .gram-caliper");
    if (drawn.length) {
      v.animate(v.svg.createDrawable(drawn), {
        draw: "0 0",
        duration: 0
      });
    }
  }

  // Returns the timeline and the times at which it is to stop. A pause() ends
  // a step; so does the end of the script.
  function buildTimeline(el, spec) {
    var v = verbs();
    prime(el, v);

    var svg = el.querySelector("svg.gram-tracing");
    var captionBox = el.querySelector(".gram-tracing-caption");
    var names = find(el, ".gram-channel");
    var scaleBar = el.querySelector(".gram-scale");
    var camera = { x: 0, y: 0, w: spec.width, h: spec.height };
    var stops = [];
    var captions = [];
    var marks = [];

    // the camera and the caption are functions of the playhead, so moving
    // backwards through the steps undoes them like everything else
    function draw(self) {
      svg.setAttribute(
        "viewBox", [camera.x, camera.y, camera.w, camera.h].join(" ")
      );
      // a close-up still has to say which channel it shows and how long it
      // is, so the names and the time scale stay at the edges of the view
      names.forEach(function (name) {
        name.setAttribute("x", camera.x + 8 * camera.w / spec.width);
      });
      if (scaleBar) {
        scaleBar.setAttribute("transform", "translate(" +
          (camera.x + camera.w - spec.width) + " " +
          (camera.y + camera.h - spec.height) + ")");
      }
      var now = self ? self.currentTime : 0;
      var text = "";
      var strength = 1;
      captions.forEach(function (c) {
        if (now > c.at || (c.at === 0 && now > 0)) {
          text = c.text;
          strength = c.duration ? Math.min(1, (now - c.at) / c.duration) : 1;
        }
      });
      if (captionBox.textContent !== text) captionBox.textContent = text;
      captionBox.style.opacity = strength;
    }

    var tl = v.createTimeline({
      autoplay: false,
      defaults: { ease: "inOutQuad" },
      onRender: draw
    });

    spec.ops.forEach(function (op) {
      if (op.type === "pause") {
        if (tl.duration > (stops[stops.length - 1] || 0)) stops.push(tl.duration);
        return;
      }
      if (op.type === "caption") {
        captions.push({
          at: tl.duration < 1 ? 0 : tl.duration,
          text: op.text,
          duration: dur(op.duration)
        });
        // something has to occupy the time, or the step would have no length
        tl.add({ t: 0 }, { t: 1, duration: Math.max(dur(op.duration), 1) });
        return;
      }
      if (op.type === "zoom") {
        tl.add(camera, {
          x: op.box[0], y: op.box[1], w: op.box[2], h: op.box[3],
          duration: Math.max(dur(op.duration), 1)
        });
        return;
      }
      if (op.type === "focus") {
        var first = true;
        find(el, ".gram-lane").forEach(function (lane, i) {
          var strength = op.lanes.indexOf(i) < 0 ? 0.13 : 1;
          var trace = find(el, ".gram-trace")[i];
          tl.add([lane, trace], {
            opacity: strength, duration: dur(op.duration)
          }, first ? undefined : "<<");
          first = false;
        });
        return;
      }
      if (op.type === "clear") {
        if (marks.length) {
          tl.add(marks.slice(), { opacity: 0, duration: dur(op.duration) });
          marks = [];
        }
        return;
      }

      var targets = find(el, op.targets);
      if (!targets.length) return;
      if (op.type !== "reveal") marks = marks.concat(targets);
      if (op.label) marks = marks.concat(find(el, op.label));

      if (op.type === "label" || op.type === "highlight") {
        tl.add(targets, { opacity: [0, 1], duration: dur(op.duration) });
        return;
      }

      if (op.type === "reveal") {
        tl.add(v.svg.createDrawable(targets), {
          draw: ["0 0", "0 1"],
          duration: dur(op.duration),
          delay: v.stagger(dur(op.stagger))
        });
      } else if (op.type === "arrow" || op.type === "emphasize" || op.type === "caliper") {
        tl.add(
          v.svg.createDrawable(targets),
          { draw: ["0 0", "0 1"], duration: dur(op.duration) },
          // run into the verb before, but never back across a pause
          tl.duration > (stops[stops.length - 1] || 0) ? "-=150" : undefined
        );
      }

      if (op.label) {
        var labels = find(el, op.label);
        if (labels.length) {
          tl.add(
            labels,
            { opacity: [0, 1], duration: dur(250), ease: "outExpo" },
            "-=" + dur(150)
          );
        }
      }
    });

    if (tl.duration > (stops[stops.length - 1] || 0)) stops.push(tl.duration);
    return { timeline: tl, stops: stops, draw: draw };
  }

  // --- playback by steps -----------------------------------------
  //
  // The timeline only ever runs from one stop to the next. A frame loop
  // watches for the stop, because a timeline has no notion of playing part way.

  function addPlayback(el, instance) {
    var tl = instance.timeline;
    var stops = instance.stops;
    instance.step = 0;

    function report() {
      var box = el.querySelector(".gram-tracing-step");
      if (box) box.textContent = "Step " + instance.step + " of " + stops.length;
    }

    function halt() {
      window.cancelAnimationFrame(instance.frame);
      tl.pause();
    }

    function seek(step) {
      halt();
      instance.step = Math.max(0, Math.min(step, stops.length));
      tl.seek(instance.step ? stops[instance.step - 1] : 0);
      instance.draw(tl);
      report();
    }

    function watch(target) {
      if (tl.currentTime >= target) {
        halt();
        tl.seek(target);
        return;
      }
      instance.frame = window.requestAnimationFrame(function () { watch(target); });
    }

    instance.next = function () {
      if (instance.step >= stops.length) return;
      // asked to move on mid-step: finish this one first, then start the next
      if (instance.step > 0) seek(instance.step);
      instance.step += 1;
      report();
      tl.play();
      watch(stops[instance.step - 1]);
    };
    instance.back = function () { seek(instance.step - 1); };
    instance.restart = function () { seek(0); instance.next(); };
    instance.finish = function () { seek(stops.length); };
    instance.present = function () {
      if (document.fullscreenElement) document.exitFullscreen();
      else if (el.requestFullscreen) el.requestFullscreen();
      el.focus();
    };
    instance.halt = halt;
    report();
  }

  // --- picking a point -------------------------------------------
  //
  // Reports a click as a sample on a channel. The controller decides what the
  // point is for; nothing is drawn here.

  function addPicking(el, spec) {
    if (!window.Shiny) return;
    var svg = el.querySelector("svg.gram-tracing");
    svg.addEventListener("click", function (event) {
      var matrix = svg.getScreenCTM();
      if (!matrix) return;
      var p = new DOMPoint(event.clientX, event.clientY)
        .matrixTransform(matrix.inverse());
      var lane = Math.floor(p.y / spec.lane);
      if (p.x < 0 || p.x > spec.width || !spec.channels[lane]) return;
      Shiny.setInputValue(el.id + "_point", {
        sample: Math.round(spec.begin + p.x / spec.width * (spec.end - spec.begin)),
        channel: spec.channels[lane]
      }, { priority: "event" });
    });
  }

  // arrows and space, as in any slide deck, while the tracing has the focus
  function addKeys(el, instance) {
    el.tabIndex = 0;
    el.onkeydown = function (event) {
      if (event.target.closest("button") && event.key === " ") return;
      if (event.key === "ArrowRight" || event.key === " " || event.key === "PageDown") {
        instance.next();
      } else if (event.key === "ArrowLeft" || event.key === "PageUp") {
        instance.back();
      } else {
        return;
      }
      event.preventDefault();
    };
  }

  // --- lifecycle -------------------------------------------------

  GRAMAnim.create = function (el, cfg) {
    GRAMAnim.destroy(el.id);

    el.innerHTML = "";
    el.classList.add("gram-tracing-holder");

    var stage = document.createElement("div");
    stage.className = "gram-tracing-stage";
    stage.innerHTML = cfg.spec.svg;
    el.appendChild(stage);

    var captionBox = document.createElement("div");
    captionBox.className = "gram-tracing-caption";
    captionBox.setAttribute("aria-live", "polite");
    el.appendChild(captionBox);

    var instance = { timeline: null };
    if (cfg.controls) {
      buildControls(el, function () {
        return instance;
      });
    }

    var built = buildTimeline(el, cfg.spec);
    instance.timeline = built.timeline;
    instance.stops = built.stops;
    instance.draw = built.draw;
    addPlayback(el, instance);
    addKeys(el, instance);
    addPicking(el, cfg.spec);
    GRAMAnim.instances[el.id] = instance;
    // the editor asks for the finished picture, an audience for the first step
    if (cfg.start === "end") instance.finish();
    else if (cfg.autoplay) instance.next();
    return instance;
  };

  GRAMAnim.destroy = function (id) {
    var instance = GRAMAnim.instances[id];
    if (!instance) return;
    if (instance.halt) instance.halt();
    if (instance.timeline) {
      if (typeof instance.timeline.revert === "function") {
        instance.timeline.revert();
      } else {
        instance.timeline.pause();
      }
    }
    delete GRAMAnim.instances[id];
  };
})();
