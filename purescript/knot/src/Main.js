const pitch = 40;
const radius = 14;
const inputY = 29;
const resultY = 103;
const aliasY = 190;

export const preventDefault = (e) => () => e.preventDefault();

// Figure class → spec builder. Anything else is a list figure (figureSpec).
const specBuilders = {
  "knot-tiler": tilerSpec,
  "knot-fibs": fibsSpec,
};

export const mountFigures = (api) => () => {
  const mount = () => {
    document.querySelectorAll(".knot-figure").forEach((root, index) => {
      const kind = Object.keys(specBuilders).find((cls) =>
        root.classList.contains(cls),
      );
      const build = kind ? specBuilders[kind] : figureSpec;
      mountDiagram(root, index, api, build(root, api));
    });
    api.onReady();
    // Capture phase, so it runs whether or not the link's own handler loads
    // anything new.
    document.addEventListener(
      "click",
      (event) => {
        if (event.target.closest && event.target.closest("a.loadknot")) {
          flashFigures();
        }
      },
      true,
    );
  };
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", mount, { once: true });
  } else {
    mount();
  }
};

const verdictLabels = {
  success: "Passed",
  failure: "Failed",
  suspect: "False positive",
};

function mountDiagram(root, id, api, spec) {
  const motion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const colPitch = spec.pitch || pitch;
  const colX = (col) => colPitch * col + colPitch / 2;
  // Cursors are Numbers, or BigInts for specs whose timelines outgrow them.
  const minCursor = spec.minCursor || 0;
  const offset = (c, d) => (typeof c === "bigint" ? c + BigInt(d) : c + d);
  const clamp = (c, lo, hi) => {
    const capped = c > hi ? hi : c;
    return capped < lo ? lo : capped;
  };
  // Where Reset, a new input, and replaying land: past any seeding steps.
  const start = () =>
    clamp(spec.startCursor ? spec.startCursor() : minCursor, minCursor, total);
  const format = spec.formatCursor || String;
  const linearScale = (extent) => ({
    max: extent,
    toPosition: (c) => c,
    fromPosition: (p) => p,
  });
  const speeds = spec.speeds || [
    ["0.5", "½×"],
    ["1", "1×"],
    ["2", "2×"],
  ];

  // The figure's authored content (prose + .loadknot links) becomes its
  // caption. Move the nodes rather than re-serializing, so link handlers that
  // were already bound stay attached.
  const caption = document.createElement("div");
  caption.className = "knot-caption";
  caption.append(...root.childNodes);

  root.innerHTML = `
    ${spec.fieldsHtml || ""}
    <div class="knot-diagram">
      <svg class="knot-labels" width="66" height="${spec.diagramHeight}" aria-hidden="true">
        ${spec.labels
          .map(
            (l) =>
              `<text x="9" y="${l.y}"${l.sub ? ' class="knot-sub"' : ""}>${l.name}</text>`,
          )
          .join("")}
      </svg>
      <div class="knot-scroll" tabindex="0" role="region" aria-label="${spec.regionLabel || "Scrollable diagram"}" aria-keyshortcuts="ArrowLeft ArrowRight Home End Space">
        <svg class="knot-grid" height="${spec.diagramHeight}" role="img"></svg>
      </div>
    </div>
    ${spec.keyHtml || ""}
    <div class="knot-controls">
      <button type="button" data-action="play">Play</button>
      <button type="button" data-action="reset">Reset</button>
      <label class="knot-speed">Speed <select aria-label="Playback speed">
        ${speeds.map(([v, lbl]) => `<option value="${v}"${v === "1" ? " selected" : ""}>${lbl}</option>`).join("")}
      </select></label>
      <div class="knot-timeline">
        <button type="button" data-action="previous" aria-label="Previous step" title="Previous step">←</button>
        <div class="knot-track">
          <input type="range" aria-label="Evaluation step">
          <button type="button" class="knot-end" data-action="end" hidden aria-label="${spec.endLabel || "Last step"}" title="${spec.endLabel || "Last step"}"></button>
        </div>
        <button type="button" data-action="next" aria-label="Next step" title="Next step">→</button>
        <output></output>
      </div>
    </div>
    <div class="knot-description">
      <div><code class="knot-reduction"></code><p class="knot-status" role="status"></p></div>
      ${
        spec.clauses && spec.clauses.length
          ? `<pre class="knot-code"><code>${spec.clauses
              .map((c) => `<span data-rule="${c.rule}">${c.line}</span>`)
              .join("\n")}</code></pre>`
          : ""
      }
    </div>`;
  if (caption.textContent.trim()) root.append(caption);

  const find = (selector) => root.querySelector(selector);
  const grid = find(".knot-grid");
  const scroller = find(".knot-scroll");
  const timeline = find(".knot-timeline input");
  const track = find(".knot-track");
  const ticks = document.createElement("div");
  ticks.className = "knot-ticks";
  ticks.setAttribute("aria-hidden", "true");
  track.append(ticks);
  const counter = find(".knot-timeline output");
  const status = find(".knot-status");
  const equation = find(".knot-reduction");
  let shownOutcome = "";
  const button = (action) => find(`[data-action="${action}"]`);
  const ruleLines = root.querySelectorAll("[data-rule]");

  // `total` is the last step evaluation reaches; `extent` is how far the
  // timeline runs. Steps past `total` show on the timeline but are unreachable.
  let total = 0;
  let extent = 0;
  let scale = linearScale(0);
  let cursor = minCursor;
  let playing = false;
  let frame = null;
  let timer = null;
  let pending = -1;
  let valid = true;

  function renderCell(c) {
    const active = c.active ? " active" : "";
    const extra = c.classes ? ` ${c.classes}` : "";
    const hw = spec.cellHalfWidth || 14;
    return `<g class="knot-cell ${api.tone(c.value)}${active}${extra}" data-row="${c.row || "input"}"
      data-index="${c.index}" data-value="${c.value}" transform="translate(${colX(c.col)} ${c.y})">
      <rect x="${-hw}" y="-14" width="${hw * 2}" height="28"/>
      <text class="knot-value" y="1">${c.value}</text>
      <text class="knot-index" y="24">${c.index}</text>
    </g>`;
  }

  function renderShare(s) {
    const start = colX(s.fromCol) + (s.dxStart !== undefined ? s.dxStart : 11);
    const end = colX(s.toCol) - (s.dxEnd !== undefined ? s.dxEnd : 10);
    const down = s.toY > s.fromY;
    const midY1 = s.fromY + (down ? 41 : -38);
    const midY2 = s.toY + (down ? -32 : 30);
    const cls = `knot-share${s.revealed ? " revealed" : ""}${s.incoming ? " incoming" : ""}${s.outgoing ? " outgoing" : ""}`;
    return `<path class="${cls}" marker-end="url(#knot-share-${id})"
      d="M ${start} ${s.fromY} C ${start} ${midY1}, ${end} ${midY2}, ${end} ${s.toY}"/>`;
  }

  function draw(stepIdx, animating) {
    const scene = spec.buildScene(cursor, stepIdx, animating);
    const width = Math.max(colPitch, scene.width);
    grid.setAttribute("width", width);
    grid.setAttribute("viewBox", `0 0 ${width} ${spec.diagramHeight}`);
    if (scene.ariaLabel) grid.setAttribute("aria-label", scene.ariaLabel);

    const highlights = (scene.highlights || [])
      .map(
        (h) =>
          `<rect class="knot-column${h.kind ? ` knot-column-${h.kind}` : ""}" x="${colX(h.col) - (colPitch / 2 - 2)}" y="3" width="${colPitch - 4}" height="${h.height !== undefined ? h.height : spec.diagramHeight - 7}"/>`,
      )
      .join("");
    const shares = (scene.shares || []).map(renderShare).join("");
    const edges = (scene.edges || [])
      .map(
        (e) =>
          `<path class="knot-edge ${e.kind || "selected"} ${api.tone(String(e.value))}" data-origin="${e.row || "input"}"
            d="M ${colX(e.col)} ${e.from} V ${e.to}" ${e.animated ? `marker-end="url(#knot-arrow-${e.kind || "selected"}-${id})"` : ""}/>`,
      )
      .join("");
    const animatedEdges = (scene.edges || []).filter((e) => e.animated);
    const tokens = animating
      ? animatedEdges
          .map(
            (e) =>
              `<g class="knot-token ${api.tone(String(e.value))}" transform="translate(${colX(e.col)} ${e.from})">
                <circle r="${spec.tokenRadius || 10}"/><text class="knot-value" y="1">${e.value}</text>
              </g>`,
          )
          .join("")
      : "";
    const cells = (scene.cells || []).map(renderCell).join("");
    const outcome = currentOutcome();
    const verdict =
      outcome && scene.verdictAt ? renderVerdict(outcome, scene.verdictAt) : "";

    grid.innerHTML = `
      <defs>${["selected", "conflicting", "comparison"]
        .map(
          (kind) => `
        <marker id="knot-arrow-${kind}-${id}" markerWidth="7" markerHeight="7" refX="6" refY="3.5" orient="auto" markerUnits="userSpaceOnUse">
          <path class="knot-head ${kind}" d="M 0 0 L 7 3.5 L 0 7 Z"/>
        </marker>`,
        )
        .join("")}
      <marker id="knot-share-${id}" markerWidth="6" markerHeight="6" refX="5.5" refY="3" orient="auto" markerUnits="userSpaceOnUse">
        <path class="knot-share-head" d="M 0 0 L 6 3 L 0 6 Z"/>
      </marker></defs>
      ${highlights}${shares}${edges}${cells}${verdict}
      ${animating && scene.pulse ? '<circle class="knot-feedback-pulse" r="4"/>' : ""}
      ${tokens}`;
    return animatedEdges;
  }

  function update(stepIdx, showReduction = true) {
    const view = spec.statusView(cursor, stepIdx, showReduction);
    const lo = total ? scale.toPosition(minCursor) : 0;
    const hi = total ? scale.max : 0;
    timeline.min = lo;
    timeline.max = hi;
    timeline.value = total ? scale.toPosition(cursor) : 0;
    timeline.setAttribute(
      "aria-valuetext",
      `Step ${format(cursor)} of ${format(total)}`,
    );
    counter.value = `${total ? format(cursor) : 0} / ${format(total)}`;
    // Reserve the widest reading so the track doesn't shift during playback.
    counter.style.minWidth = `${2 * format(total).length + 3}ch`;
    const unreached = Boolean(total) && extent > total && hi > lo;
    button("end").hidden = !unreached;
    track.classList.toggle("unreached", unreached);
    if (unreached) {
      const end = (scale.toPosition(total) - lo) / (hi - lo);
      track.style.setProperty("--end", String(end));
    }
    button("play").textContent = playing ? "Pause" : "Play";
    button("previous").disabled =
      !valid || (cursor <= minCursor && pending < 0);
    button("next").disabled = !valid || cursor >= total;
    button("reset").disabled = !valid || (cursor === start() && pending < 0);
    for (const line of ruleLines) {
      const active =
        view.activeRule !== "" && line.dataset.rule === view.activeRule;
      line.classList.toggle("active", active);
      if (active) line.setAttribute("aria-current", "step");
      else line.removeAttribute("aria-current");
    }
    equation.textContent = view.equation;
    const animatingThis = pending >= 0 && pending === stepIdx;
    if (!animatingThis && status.textContent !== view.status) {
      status.textContent = view.status;
    }
    showOutcome(currentOutcome());
  }

  // "success" / "failure" / "suspect" (a false positive) once evaluation
  // finishes. The badge is redrawn, and so re-animates, with the scene.
  function currentOutcome() {
    return valid && total && cursor >= total && spec.outcome
      ? spec.outcome()
      : "";
  }

  function renderVerdict(outcome, at) {
    const x = colX(at.col) - colPitch / 2 + 16;
    return `<g class="knot-verdict ${outcome}" transform="translate(${x} ${at.y})" role="img" aria-label="${verdictLabels[outcome]}">
      <title>${verdictLabels[outcome]}</title>
      <g class="knot-verdict-pop">
        <g transform="scale(1.2) translate(-10 -10)">
          <circle cx="10" cy="10" r="9"/>
          ${
            outcome === "failure"
              ? '<path pathLength="1" d="M 6.5 6.5 L 13.5 13.5 M 13.5 6.5 L 6.5 13.5"/>'
              : '<path pathLength="1" d="M 5.5 10.5 L 8.7 13.5 L 14.5 6.8"/>'
          }
        </g>
        ${outcome === "suspect" ? '<text class="knot-verdict-doubt" x="14" y="6">?</text>' : ""}
      </g>
    </g>`;
  }

  function showOutcome(outcome) {
    if (outcome === shownOutcome) return;
    shownOutcome = outcome;
    root.classList.remove("knot-success", "knot-failure", "knot-suspect");
    if (!outcome) return;
    void root.offsetWidth; // restart the glow
    root.classList.add(`knot-${outcome}`);
  }

  function bringIntoView(stepIdx) {
    const col = spec.focusCol(stepIdx);
    if (col < 0) return;
    const center = colX(col);
    if (
      center + colPitch > scroller.scrollLeft + scroller.clientWidth ||
      center < scroller.scrollLeft + colPitch
    ) {
      scroller.scrollLeft = Math.max(0, center - scroller.clientWidth / 2);
    }
  }

  function render(follow = false) {
    const stepIdx = offset(cursor, -1);
    grid.classList.remove("tracing-feedback");
    draw(stepIdx, false);
    update(stepIdx);
    if (follow) bringIntoView(stepIdx);
  }

  function stopMotion() {
    if (frame !== null) cancelAnimationFrame(frame);
    if (timer !== null) clearTimeout(timer);
    frame = null;
    timer = null;
    pending = -1;
    playing = false;
  }

  function seek(next) {
    stopMotion();
    cursor = clamp(next, minCursor, total);
    render(true);
    if (cursor <= minCursor) scroller.scrollLeft = 0;
  }

  function animateStep(direction = 1) {
    if (spec.instantPlayback) {
      cursor = offset(cursor, direction);
      render(true);
      if (playing && cursor < total) {
        const speed = Number(find(".knot-speed select").value);
        timer = setTimeout(
          () => animateStep(1),
          (motion.matches ? 240 : 110) / speed,
        );
      } else {
        stopMotion();
        update(offset(cursor, -1));
      }
      return;
    }

    const backwards = direction < 0;
    if (backwards) cursor -= 1;
    const stepIdx = cursor;
    pending = stepIdx;
    const reduced = motion.matches;
    const speed = Number(find(".knot-speed select").value);
    const paths = reduced ? [] : draw(stepIdx, true);
    const tokens = Array.from(grid.querySelectorAll(".knot-token"));
    const pulse = !reduced ? grid.querySelector(".knot-feedback-pulse") : null;
    const incoming = pulse && grid.querySelector(".knot-share.incoming");
    const incomingLength = incoming && incoming.getTotalLength();
    const duration =
      ((playing ? (reduced ? 350 : 850) : 420) + (pulse ? 140 : 0)) / speed;
    const revealAt = reduced ? 0 : 0.72;
    const handoff = pulse ? 0.33 : 0.15;
    let start;
    let revealed = false;

    update(stepIdx, !pulse || backwards);
    bringIntoView(stepIdx);

    function animateProgress(progress) {
      const position = backwards ? 1 - progress : progress;
      const tracing = position < handoff;
      if (pulse) {
        if (grid.classList.contains("tracing-feedback") !== tracing) {
          grid.classList.toggle("tracing-feedback", tracing);
          update(stepIdx, !tracing);
        }
        pulse.style.visibility = tracing ? "visible" : "hidden";
        if (tracing && incoming) {
          const point = incoming.getPointAtLength(
            (incomingLength * position) / handoff,
          );
          pulse.setAttribute("cx", point.x);
          pulse.setAttribute("cy", point.y);
        }
      }
      const time = Math.max(0, (position - handoff) / (1 - handoff));
      const eased = time * time * (3 - 2 * time);
      tokens.forEach((token, i) => {
        const { col, from, to } = paths[i];
        token.style.visibility = pulse && tracing ? "hidden" : "visible";
        token.setAttribute(
          "transform",
          `translate(${colX(col)} ${from + (to - from) * eased})`,
        );
      });
    }
    if (!reduced) animateProgress(0);

    function tick(now) {
      if (start === undefined) start = now;
      const progress = (now - start) / duration;
      if (!revealed && progress >= revealAt) {
        pending = -1;
        if (!backwards) cursor += 1;
        revealed = true;
        render(backwards);
      } else if (!revealed) {
        animateProgress(progress / revealAt);
      }
      if (progress < 1) frame = requestAnimationFrame(tick);
      else if (playing && cursor < total) animateStep(1);
      else {
        frame = null;
        playing = false;
        update(cursor - 1);
      }
    }
    frame = requestAnimationFrame(tick);
  }

  function stepBy(direction) {
    seek(cursor);
    const target = offset(cursor, direction);
    if (target < minCursor || target > total) return;
    if (motion.matches || spec.instantPlayback) seek(target);
    else animateStep(direction);
  }

  function toggle() {
    if (playing) seek(cursor);
    else if (total > start()) {
      seek(cursor >= total ? start() : cursor);
      playing = true;
      animateStep(1);
    }
  }

  button("play").addEventListener("click", toggle);
  button("previous").addEventListener("click", () => stepBy(-1));
  button("next").addEventListener("click", () => stepBy(1));
  button("reset").addEventListener("click", () => seek(start()));
  button("end").addEventListener("click", () => seek(total));
  timeline.addEventListener("input", () =>
    seek(scale.fromPosition(Number(timeline.value))),
  );
  scroller.addEventListener("keydown", (event) => {
    const actions = {
      ArrowLeft: () => stepBy(-1),
      ArrowRight: () => stepBy(1),
      Home: () => seek(start()),
      End: () => seek(total),
      " ": toggle,
    };
    if (
      !valid ||
      !Object.hasOwn(actions, event.key) ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey
    )
      return;
    event.preventDefault();
    actions[event.key]();
  });
  motion.addEventListener("change", () => seek(cursor));

  const ctx = {
    find,
    setTotal(nextTotal, nextExtent = nextTotal) {
      total = nextTotal;
      extent = nextExtent;
      scale = spec.timelineScale
        ? spec.timelineScale(extent)
        : linearScale(extent);
      // Optional scale ticks: {position, label?, minor?}; labelled ones are
      // major.
      const marks = scale.ticks || [];
      const lo = scale.toPosition(minCursor);
      const reach = total ? scale.toPosition(total) : lo;
      track.classList.toggle("has-ticks", marks.length > 0);
      ticks.innerHTML = marks
        .map((t) => {
          const at = scale.max > lo ? (t.position - lo) / (scale.max - lo) : 0;
          const size =
            t.label !== undefined ? " major" : t.minor ? " minor" : "";
          const cls = `knot-tick${size}${t.position > reach ? " unreached" : ""}`;
          return `<span class="${cls}" style="--at: ${at}">${t.label !== undefined ? `<span>${t.label}</span>` : ""}</span>`;
        })
        .join("");
    },
    setValid(isValid, errorMsg) {
      valid = isValid;
      if (!valid) {
        seek(minCursor);
        if (errorMsg !== undefined) status.textContent = errorMsg;
        button("play").disabled = true;
        button("next").disabled = true;
        timeline.disabled = true;
      } else {
        button("play").disabled = false;
        timeline.disabled = false;
        seek(start());
      }
    },
    seek,
  };
  spec.init(ctx);
}

// Example / Input (/ Period) fields for figures synced through the shared store.
function syncedFieldsHtml(api, withPeriod) {
  return `
      <div class="knot-fields">
        <label>Example <select class="knot-example"><option value="">Custom</option>
          ${api.examples.map((ex, i) => `<option value="${i}">${ex.name}</option>`).join("")}
        </select></label>
        <label>Input <input class="knot-input" type="text" maxlength="${api.maxInputLength}" spellcheck="false"
          autocomplete="off" autocapitalize="off"></label>
        ${withPeriod ? '<label>Period <input class="knot-period" type="number" min="1" step="1" required></label>' : ""}
      </div>`;
}

// Calls `load(example)` whenever a preset (not "Custom") is picked.
function onPresetPicked(api, preset, load) {
  preset.addEventListener("change", () => {
    const ex = preset.value === "" ? null : api.examples[Number(preset.value)];
    if (ex) {
      load(ex);
      flashFigures();
    }
  });
}

// Briefly highlights every synced figure after a new input is loaded in.
function flashFigures() {
  document.querySelectorAll(".knot-figure").forEach((root) => {
    if (!root.querySelector(".knot-fields")) return;
    root.classList.remove("knot-loaded");
    void root.offsetWidth; // restart the animation
    root.classList.add("knot-loaded");
  });
}

function figureSpec(root, api) {
  const mode = root.classList.contains("knot-compare")
    ? "compare"
    : root.classList.contains("knot-backfill")
      ? "backfill"
      : "fused";
  const compare = mode === "compare";
  let input = "";
  let period = 1;
  let trace = [];

  // The trace stops at the first conflict. The lenient comparison can pass
  // where the exact (fused) check conflicts: a false positive.
  function outcome() {
    const conflicts = (t) => t.length > 0 && t[t.length - 1].conflict;
    if (conflicts(trace)) return "failure";
    return compare && conflicts(api.trace("fused", input, period))
      ? "suspect"
      : "success";
  }

  return {
    diagramHeight: compare ? 143 : 226,
    regionLabel: "Scrollable list diagram",
    endLabel: "Jump to conflict",
    startCursor: () => (compare ? period : 0),
    outcome,
    fieldsHtml: syncedFieldsHtml(api, true),
    labels: compare
      ? [
          { name: "input", y: inputY },
          { name: "input", y: resultY },
          { name: "shifted", y: resultY + 15, sub: true },
        ]
      : [
          { name: "input", y: inputY },
          { name: "res", y: resultY },
          { name: "res", y: aliasY },
          { name: "same list", y: aliasY + 15, sub: true },
        ],
    keyHtml: compare
      ? ""
      : '<div class="knot-key"><span class="knot-key-share">Same element of <code>res</code></span><span class="knot-key-check">Compatibility check</span><span>Unevaluated ·</span></div>',
    clauses: compare ? [] : api.clausesFor(mode),

    buildScene(cursor, stepIdx, animating) {
      const view = api.stepView(mode, trace, cursor, stepIdx, true, false);
      const column = view.column;
      const values = Array.from(input, (_, i) =>
        i < cursor ? trace[i].output : "·",
      );
      const shares = compare
        ? []
        : values.map((val, i) => ({
            fromCol: i,
            fromY: resultY + 12,
            toCol: i + period,
            toY: aliasY - 12,
            revealed: val !== "·",
            incoming: i + period === column,
            outgoing: i === column && !animating,
          }));
      const cells = [
        ...Array.from(input, (val, i) => ({
          index: i,
          col: i,
          y: inputY,
          value: val,
          active: i === column,
          row: "input",
        })),
        ...(compare
          ? Array.from(input, (val, i) => ({
              index: i,
              col: i + period,
              y: resultY,
              value: val,
              active: i + period === column,
              row: "shifted",
              classes: i + period >= input.length ? "ghost" : "",
            }))
          : values.flatMap((val, i) => [
              {
                index: i,
                col: i,
                y: resultY,
                value: val,
                active: i === column,
                row: "result",
              },
              {
                index: i,
                col: i + period,
                y: aliasY,
                value: val,
                active: i === column || i + period === column,
                row: "alias",
              },
            ])),
      ];
      return {
        width: (input.length + period) * pitch,
        ariaLabel: compare
          ? `Input: ${input}; same input, shifted ${period} columns`
          : `Input: ${input}; res: ${values.map((v) => (v === "·" ? "unevaluated" : v)).join(", ")}; bottom row: same elements, shifted ${period} columns`,
        highlights: column >= 0 ? [{ col: column }] : [],
        shares,
        edges: view.edges.map((e) => ({
          col: column,
          from: e.from,
          to: e.to,
          value: e.value,
          kind: e.kind,
          row: e.row,
          animated: e.animated,
        })),
        cells,
        pulse: !compare && view.hasFeedback,
        verdictAt: { col: input.length, y: compare ? inputY : resultY },
      };
    },

    statusView(cursor, stepIdx, showReduction) {
      const view = api.stepView(
        mode,
        trace,
        cursor,
        stepIdx,
        showReduction,
        false,
      );
      return cursor >= trace.length && outcome() === "suspect"
        ? { ...view, status: `${view.status}?` }
        : view;
    },

    focusCol(stepIdx) {
      return stepIdx >= 0 && stepIdx < trace.length ? trace[stepIdx].index : -1;
    },

    init(ctx) {
      const editor = ctx.find(".knot-input");
      const periodField = ctx.find(".knot-period");
      const preset = ctx.find(".knot-example");
      function configure() {
        const check = api.validate(editor.value, periodField.value);
        editor.setAttribute("aria-invalid", String(!check.validInput));
        periodField.max = Math.max(1, editor.value.length);
        periodField.setAttribute("aria-invalid", String(!check.validPeriod));
        if (!check.valid) {
          ctx.setValid(false, check.error);
          return;
        }
        const unchanged = input === editor.value && period === check.period;
        api.setModel(editor.value, check.period)();
        if (unchanged) ctx.setValid(true);
      }
      onPresetPicked(api, preset, (ex) => {
        editor.value = ex.input;
        periodField.value = ex.period;
        configure();
      });
      for (const field of [editor, periodField]) {
        field.addEventListener("input", () => {
          preset.value = "";
          configure();
        });
      }
      api.subscribe((model) => () => {
        input = model.input;
        period = model.period;
        trace = api.trace(mode, input, period);
        editor.value = input;
        editor.setAttribute("aria-invalid", "false");
        periodField.max = Math.max(1, input.length);
        periodField.value = period;
        periodField.setAttribute("aria-invalid", "false");
        preset.value = api.presetIndex(input, period);
        ctx.setTotal(trace.length, input.length);
        ctx.setValid(true);
      })();
    },
  };
}

// allCandidates order: every length-1 string, then length 2, ..., each layer
// in replicateM order. Ranks are 1-based BigInts, since a 128-letter input
// has about 6^128 candidates. (No BigInt literals: the site's JS minifier
// can't parse them.)
const zero = BigInt(0);
const one = BigInt(1);

function candidateCount(alphabet, maxLength) {
  const base = BigInt(alphabet.length);
  let layer = one;
  let count = zero;
  for (let k = 0; k < maxLength; k++) {
    layer *= base;
    count += layer;
  }
  return count;
}

function candidateRank(alphabet, tile) {
  let offset = zero;
  for (const ch of tile) {
    offset = offset * BigInt(alphabet.length) + BigInt(alphabet.indexOf(ch));
  }
  return candidateCount(alphabet, tile.length - 1) + offset + one;
}

function candidateAt(alphabet, rank) {
  const base = BigInt(alphabet.length);
  let rest = rank - one;
  let layer = base;
  let length = 1;
  while (rest >= layer) {
    rest -= layer;
    layer *= base;
    length += 1;
  }
  let out = "";
  for (let i = 0; i < length; i++) {
    out = alphabet[Number(rest % base)] + out;
    rest /= base;
  }
  return out;
}

const superscripts = "⁰¹²³⁴⁵⁶⁷⁸⁹";

function formatCount(n) {
  const digits = String(n);
  if (digits.length <= 12) return Number(digits).toLocaleString("en-US");
  const exponent = Array.from(
    String(digits.length - 1),
    (d) => superscripts[d],
  ).join("");
  return `${digits[0]}.${digits.slice(1, 3)}×10${exponent}`;
}

function power(k) {
  if (k < 3) return `1${"0".repeat(k)}`; // no `**`: the minifier can't parse it
  return `10${Array.from(String(k), (d) => superscripts[d]).join("")}`;
}

function tilerSpec(_root, api) {
  const alphabet = api.tilerAlphabet;
  let input = "";
  let syncedPeriod = 1;
  let found = false;
  let last = zero;
  let cached = { rank: zero, step: null };

  function stepAt(rank) {
    if (cached.rank !== rank) {
      const candidate = candidateAt(alphabet, rank);
      cached = {
        rank,
        step: { candidate, ...api.checkCandidate(input, candidate) },
      };
    }
    return cached.step;
  }

  return {
    diagramHeight: 226,
    minCursor: one,
    instantPlayback: true,
    speeds: [
      ["0.5", "½×"],
      ["1", "1×"],
      ["4", "4×"],
      ["16", "16×"],
      ["64", "64×"],
    ],
    regionLabel: "Scrollable candidate diagram",
    endLabel: "Jump to match",
    fieldsHtml: syncedFieldsHtml(api, false),
    labels: [
      { name: "target", y: inputY },
      { name: "cycled", y: resultY },
      { name: "short-", y: resultY + 13, sub: true },
      { name: "circuits", y: resultY + 24, sub: true },
      { name: "cand", y: aliasY },
    ],
    formatCursor: formatCount,
    outcome: () => (found ? "success" : "failure"),

    // Logarithmic, snapped to whole candidates, ticked at powers of 10.
    timelineScale(extent) {
      const steps = 10000;
      const span = Math.log(Number(extent));
      const top = Math.log10(Number(extent));
      const decades = Math.floor(top + 1e-9);
      const at = (log10) => Math.round((steps * log10 * Math.LN10) / span);
      const stride =
        [1, 2, 5, 10, 20, 25, 50].find((s) => decades / s <= 6) || 100;
      const ticks = [];
      for (let k = 0; k <= decades; k++) {
        if (k % stride === 0) ticks.push({ position: at(k), label: power(k) });
        else if (decades <= 60) ticks.push({ position: at(k) });
        // 2×, 3×, … 9× within each decade, bunching up toward the next power.
        if (decades > 12) continue;
        for (let m = 2; m <= 9; m++) {
          const log = k + Math.log10(m);
          if (log <= top) ticks.push({ position: at(log), minor: true });
        }
      }
      return {
        max: steps,
        ticks,
        toPosition: (c) => Math.round((steps * Math.log(Number(c))) / span),
        fromPosition(p) {
          const rank = BigInt(Math.round(Math.exp((p / steps) * span)));
          return rank < one ? one : rank > extent ? extent : rank;
        },
      };
    },

    buildScene(cursor) {
      if (!input || cursor < one || cursor > last) {
        return { width: pitch, cells: [] };
      }
      const step = stepAt(cursor);
      const checks = step.checks;
      const mismatchIdx = step.matched ? -1 : checks.length - 1;
      const cells = [
        ...Array.from(input, (ch, i) => ({
          index: i,
          col: i,
          y: inputY,
          value: ch,
          row: "input",
          classes:
            i < checks.length
              ? checks[i].matched
                ? "tiler-match"
                : "tiler-mismatch"
              : "tiler-unreached",
        })),
        ...Array.from(input, (_, i) =>
          i < checks.length
            ? {
                index: i,
                col: i,
                y: resultY,
                value: checks[i].tile,
                row: "result",
                classes: checks[i].matched ? "tiler-match" : "tiler-mismatch",
              }
            : {
                index: i,
                col: i,
                y: resultY,
                value: "·",
                row: "result",
                classes: "pending",
              },
        ),
        ...Array.from(step.candidate, (ch, i) => ({
          index: i,
          col: i,
          y: aliasY,
          value: ch,
          row: "alias",
          classes: "tiler-seed",
        })),
      ];
      return {
        width: (Math.max(1, input.length) + 1) * pitch,
        highlights:
          mismatchIdx >= 0
            ? [{ col: mismatchIdx, height: resultY + 28, kind: "mismatch" }]
            : [],
        cells,
        verdictAt: { col: input.length, y: resultY },
      };
    },

    statusView(cursor) {
      if (!input || cursor < one || cursor > last) {
        return { activeRule: "", equation: "", status: "" };
      }
      const step = stepAt(cursor);
      const mismatchIdx = step.checks.length - 1;
      const mismatch = step.checks[mismatchIdx];
      const status = step.matched
        ? `Matched: "${step.candidate}"`
        : `Mismatch at index ${mismatchIdx}: '${mismatch.tile}' ≠ '${mismatch.target}'${
            cursor === last && !found ? "; exhausted" : ""
          }`;
      return {
        activeRule: "",
        equation: `candidate #${formatCount(cursor)} (length ${step.candidate.length}): "${step.candidate}"`,
        status,
      };
    },

    focusCol() {
      return -1;
    },

    init(ctx) {
      const editor = ctx.find(".knot-input");
      const preset = ctx.find(".knot-example");
      function configure() {
        const nextPeriod = Math.max(
          1,
          Math.min(syncedPeriod, editor.value.length || 1),
        );
        const check = api.validate(editor.value, String(nextPeriod));
        editor.setAttribute("aria-invalid", String(!check.validInput));
        if (!check.validInput) {
          ctx.setValid(false, check.error);
          return;
        }
        const unchanged = input === editor.value;
        api.setModel(editor.value, check.period)();
        if (unchanged) ctx.setValid(true);
      }
      onPresetPicked(api, preset, (ex) => {
        editor.value = ex.input;
        syncedPeriod = ex.period;
        configure();
      });
      editor.addEventListener("input", () => {
        preset.value = "";
        configure();
      });
      api.subscribe((model) => () => {
        input = model.input;
        syncedPeriod = model.period;
        const match = api.tilerMatch(input);
        const extent = candidateCount(alphabet, input.length);
        found = match !== "";
        last = found ? candidateRank(alphabet, match) : extent;
        cached = { rank: zero, step: null };
        editor.value = input;
        editor.setAttribute("aria-invalid", "false");
        preset.value = api.presetIndex(input, syncedPeriod);
        ctx.setTotal(last, extent);
        ctx.setValid(true);
      })();
    },
  };
}

function fibsSpec(_root, api) {
  const count = 20;
  const fibPitch = 48;
  const trace = api.traceFibs(count);

  return {
    startCursor: () => 2,
    diagramHeight: 226,
    pitch: fibPitch,
    cellHalfWidth: 18,
    tokenRadius: 12,
    regionLabel: "Scrollable Fibonacci diagram",
    labels: [
      { name: "fibs", y: inputY },
      { name: "fibs", y: resultY },
      { name: "tail", y: aliasY },
    ],
    keyHtml:
      '<div class="knot-key"><span class="knot-key-share">Same element of <code>fibs</code></span><span>Unevaluated ·</span></div>',
    clauses: api.fibsClauses,

    buildScene(cursor, stepIdx, animating) {
      const step = trace[stepIdx];
      const column = step ? step.index : -1;
      const values = trace.map((s, i) => (i < cursor ? String(s.value) : "·"));
      const shares = [
        ...values.map((val, i) => ({
          fromCol: i,
          fromY: resultY - 12,
          toCol: i + 2,
          toY: inputY + 12,
          dxStart: 12,
          dxEnd: 11,
          revealed: val !== "·",
          incoming: i + 2 === column,
          outgoing: i === column && !animating,
        })),
        ...values.slice(1).map((val, j) => {
          const i = j + 1;
          return {
            fromCol: i,
            fromY: resultY + 12,
            toCol: i + 1,
            toY: aliasY - 12,
            dxStart: 12,
            dxEnd: 11,
            revealed: val !== "·",
            incoming: i + 1 === column,
            outgoing: i === column && !animating,
          };
        }),
      ];
      const edges =
        step && !step.isSeed
          ? [
              {
                col: column,
                from: inputY + radius + 2,
                to: resultY - radius - 2,
                value: step.left,
                kind: "selected",
                animated: true,
              },
              {
                col: column,
                from: aliasY - radius - 2,
                to: resultY + radius + 3,
                value: step.right,
                kind: "selected",
                animated: true,
              },
            ]
          : [];
      // Each value appears three times: as fibs (top, shifted 2), as the result
      // row, and as tail fibs (bottom, shifted 1; fibs[0] has no tail slot).
      const cells = values.flatMap((val, i) => [
        {
          index: i,
          col: i + 2,
          y: inputY,
          value: val,
          active: i + 2 === column,
          row: "alias",
        },
        {
          index: i,
          col: i,
          y: resultY,
          value: val,
          active: i === column,
          row: "result",
        },
        ...(i >= 1
          ? [
              {
                index: i - 1,
                col: i + 1,
                y: aliasY,
                value: val,
                active: i + 1 === column,
                row: "alias",
              },
            ]
          : []),
      ]);
      return {
        width: (count + 2) * fibPitch,
        highlights: column >= 0 ? [{ col: column }] : [],
        shares,
        edges,
        cells,
        pulse: !!step && !step.isSeed,
      };
    },

    statusView(_cursor, stepIdx, showReduction) {
      const step = trace[stepIdx];
      return {
        activeRule: showReduction && step ? step.rule : "",
        equation: showReduction && step ? step.equation : "",
        status: step ? step.status : "Ready",
      };
    },

    focusCol(stepIdx) {
      return stepIdx >= 0 && stepIdx < trace.length ? trace[stepIdx].index : -1;
    },

    init(ctx) {
      ctx.setTotal(trace.length);
      ctx.setValid(true);
    },
  };
}
