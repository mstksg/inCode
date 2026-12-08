const pitch = 40;
const inputY = 29;
const resultY = 103;
const aliasY = 190;
const x = (column) => pitch * column + 20;

export const preventDefault = (e) => () => e.preventDefault();

export const mountFigures = (api) => () => {
  const mount = () => {
    document
      .querySelectorAll(".knot-figure")
      .forEach((root, index) =>
        root.classList.contains("knot-tiler")
          ? mountTiler(root, index, api)
          : mountFigure(root, index, api),
      );
    api.onReady();
  };
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", mount, { once: true });
  } else {
    mount();
  }
};

function mountFigure(root, id, api) {
  const mode = root.classList.contains("knot-compare")
    ? "compare"
    : root.classList.contains("knot-backfill")
      ? "backfill"
      : "fused";
  const compare = mode === "compare";
  const motion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const labels = compare
    ? [
        ["input", inputY],
        ["input", resultY],
        ["shifted", resultY + 15],
      ]
    : [
        ["input", inputY],
        ["res", resultY],
        ["res", aliasY],
        ["same list", aliasY + 15],
      ];
  const diagramHeight = compare ? 143 : 226;

  root.innerHTML = `
    <div class="knot-fields">
      <label>Example <select class="knot-example"><option value="">Custom</option>
        ${api.examples.map((ex, i) => `<option value="${i}">${ex.name}</option>`).join("")}
      </select></label>
      <label>Input <input class="knot-input" type="text" maxlength="${api.maxInputLength}" spellcheck="false"
        autocomplete="off" autocapitalize="off" aria-describedby="knot-help-${id}"></label>
      <label>Period <input class="knot-period" type="number" min="1" step="1" required></label>
      <small id="knot-help-${id}">Use 1–${api.maxInputLength} letters, digits or question marks.</small>
    </div>
    <div class="knot-diagram">
      <svg class="knot-labels" width="66" height="${diagramHeight}" aria-hidden="true">
        ${labels.map(([name, y]) => `<text x="9" y="${y}"${name.includes(" ") || name === "shifted" ? ' class="knot-sub"' : ""}>${name}</text>`).join("")}
      </svg>
      <div class="knot-scroll" tabindex="0" role="region" aria-label="Scrollable list diagram" aria-keyshortcuts="ArrowLeft ArrowRight Home End Space">
        <svg class="knot-grid" height="${diagramHeight}" role="img"></svg>
      </div>
    </div>
    ${compare ? "" : '<div class="knot-key"><span>Same element of <code>res</code></span><span>Compatibility check</span><span>Unevaluated ·</span></div>'}
    <div class="knot-controls">
      <button type="button" data-action="play">Play</button>
      <button type="button" data-action="reset">Reset</button>
      <label class="knot-speed">Speed <select aria-label="Playback speed">
        <option value="0.5">½×</option><option value="1" selected>1×</option><option value="2">2×</option>
      </select></label>
      <div class="knot-timeline">
        <button type="button" data-action="previous" aria-label="Previous step" title="Previous step">←</button>
        <input type="range" min="0" aria-label="Evaluation step">
        <button type="button" data-action="next" aria-label="Next step" title="Next step">→</button>
        <output></output>
      </div>
    </div>
    <div class="knot-description">
      <div><code class="knot-reduction"></code><p class="knot-status" role="status"></p></div>
      ${
        compare
          ? ""
          : `<pre class="knot-code"><code>${api
              .clausesFor(mode)
              .map((c) => `<span data-rule="${c.rule}">${c.line}</span>`)
              .join("\n")}</code></pre>`
      }
    </div>`;

  const find = (selector) => root.querySelector(selector);
  const grid = find(".knot-grid");
  const scroller = find(".knot-scroll");
  const timeline = find(".knot-timeline input");
  const counter = find(".knot-timeline output");
  const status = find(".knot-status");
  const equation = find(".knot-reduction");
  const button = (action) => find(`[data-action="${action}"]`);
  const ruleLines = root.querySelectorAll("[data-rule]");

  let input = "";
  let period = 1;
  let trace = [];
  let cursor = 0;
  let playing = false;
  let frame = null;
  let pending = -1;
  let valid = true;

  function cell(index, column, y, value, active, row) {
    return `<g class="knot-cell ${api.tone(value)}${active ? " active" : ""}" data-row="${row}"
      data-index="${index}" data-value="${value}" transform="translate(${x(column)} ${y})">
      <rect x="-14" y="-14" width="28" height="28"/>
      <text class="knot-value" y="1">${value}</text>
      <text class="knot-index" y="24">${index}</text>
    </g>`;
  }

  function draw(stepIdx, animating) {
    const view = api.stepView(mode, trace, cursor, stepIdx, true, false);
    const column = view.column;
    const width = (input.length + period) * pitch;
    grid.setAttribute("width", width);
    grid.setAttribute("viewBox", `0 0 ${width} ${diagramHeight}`);
    const values = Array.from(input, (_, i) =>
      i < cursor ? trace[i].output : "·",
    );
    grid.setAttribute(
      "aria-label",
      compare
        ? `Input: ${input}. Same input shifted by ${period} columns.`
        : `Input: ${input}. res: ${values.map((v) => (v === "·" ? "unevaluated" : v)).join(", ")}. The bottom row shows the same elements shifted by ${period} columns.`,
    );
    const sharing = compare
      ? ""
      : values
          .map((value, i) => {
            // Offset the endpoints from vertical argument paths and index labels.
            const start = x(i) + 11;
            const end = x(i + period) - 10;
            const incoming = i + period === column;
            const outgoing = i === column && !animating;
            return `<path class="knot-share${value !== "·" ? " revealed" : ""}${incoming ? " incoming" : ""}${outgoing ? " outgoing" : ""}"
              marker-end="url(#knot-share-${id})"
              d="M ${start} ${resultY + 12} C ${start} ${resultY + 53}, ${end} ${aliasY - 44}, ${end} ${aliasY - 12}"/>`;
          })
          .join("");
    const edges = view.edges
      .map(
        ({ from, to, value, kind, row, animated }) => `
      <path class="knot-edge ${kind} ${api.tone(value)}" data-origin="${row}"
        d="M ${x(column)} ${from} V ${to}" ${animated ? `marker-end="url(#knot-arrow-${kind}-${id})"` : ""}/>`,
      )
      .join("");
    const animatedPaths = view.edges.filter((edge) => edge.animated);
    const tokens = animating
      ? animatedPaths
          .map(
            ({ from, value }) => `
      <g class="knot-token ${api.tone(value)}" transform="translate(${x(column)} ${from})">
        <circle r="10"/><text class="knot-value" y="1">${value}</text>
      </g>`,
          )
          .join("")
      : "";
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
      ${column < 0 ? "" : `<rect class="knot-column" x="${x(column) - 18}" y="3" width="36" height="${diagramHeight - 7}"/>`}
      ${sharing}${edges}
      ${Array.from(input, (value, i) => cell(i, i, inputY, value, i === column, "input")).join("")}
      ${
        compare
          ? Array.from(input, (value, i) =>
              cell(
                i,
                i + period,
                resultY,
                value,
                i + period === column,
                "shifted",
              ),
            ).join("")
          : values
              .map(
                (value, i) =>
                  cell(i, i, resultY, value, i === column, "result") +
                  cell(
                    i,
                    i + period,
                    aliasY,
                    value,
                    i === column || i + period === column,
                    "alias",
                  ),
              )
              .join("")
      }
      ${!compare && animating && view.hasFeedback ? '<circle class="knot-feedback-pulse" r="4"/>' : ""}
      ${tokens}`;
    return animatedPaths;
  }

  function update(stepIdx, showReduction = true) {
    const view = api.stepView(
      mode,
      trace,
      cursor,
      stepIdx,
      showReduction,
      false,
    );
    timeline.max = trace.length;
    timeline.value = cursor;
    timeline.setAttribute(
      "aria-valuetext",
      `Step ${cursor} of ${trace.length}`,
    );
    counter.value = `${cursor} / ${trace.length}`;
    button("play").textContent = playing ? "Pause" : "Play";
    button("previous").disabled = cursor === 0 && pending < 0;
    button("next").disabled = cursor === trace.length;
    button("reset").disabled = cursor === 0 && pending < 0;
    for (const line of ruleLines) {
      const active =
        view.activeRule !== "" && line.dataset.rule === view.activeRule;
      line.classList.toggle("active", active);
      if (active) line.setAttribute("aria-current", "step");
      else line.removeAttribute("aria-current");
    }
    equation.textContent = view.equation;
    if (pending !== stepIdx && status.textContent !== view.status) {
      status.textContent = view.status;
    }
  }

  function bringIntoView(stepIdx) {
    if (stepIdx < 0 || stepIdx >= trace.length) return;
    const center = x(trace[stepIdx].index);
    if (
      center + pitch > scroller.scrollLeft + scroller.clientWidth ||
      center < scroller.scrollLeft + pitch
    ) {
      // Leave context around the active column without scrolling the page itself.
      scroller.scrollLeft = Math.max(0, center - scroller.clientWidth / 2);
    }
  }

  function render(follow = false) {
    const stepIdx = cursor - 1;
    grid.classList.remove("tracing-feedback");
    draw(stepIdx, false);
    update(stepIdx);
    if (follow) bringIntoView(stepIdx);
  }

  function seek(next) {
    if (frame !== null) cancelAnimationFrame(frame);
    frame = null;
    pending = -1;
    playing = false;
    cursor = Math.max(0, Math.min(next, trace.length));
    render(true);
    if (!cursor) scroller.scrollLeft = 0;
  }

  function animate(direction = 1) {
    const backwards = direction < 0;
    if (backwards) cursor -= 1;
    const stepIdx = cursor;
    const step = trace[stepIdx];
    pending = stepIdx;
    const reduced = motion.matches;
    const speed = Number(find(".knot-speed select").value);
    const hasFeedback = !compare && !!step.feedback && !reduced;
    const duration =
      ((playing ? (reduced ? 350 : 850) : 420) + (hasFeedback ? 140 : 0)) /
      speed;
    const revealAt = reduced ? 0 : 0.72;
    let start;
    let revealed = false;
    const paths = reduced ? [] : draw(stepIdx, true);
    const tokens = Array.from(grid.querySelectorAll(".knot-token"));
    const pulse = hasFeedback
      ? grid.querySelector(".knot-feedback-pulse")
      : null;
    const incoming = pulse && grid.querySelector(".knot-share.incoming");
    const incomingLength = incoming && incoming.getTotalLength();
    const handoff = pulse ? 0.33 : 0.15;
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
        if (tracing) {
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
        const { from, to } = paths[i];
        token.style.visibility = pulse && tracing ? "hidden" : "visible";
        token.setAttribute(
          "transform",
          `translate(${x(step.index)} ${from + (to - from) * eased})`,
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
      else if (playing && cursor < trace.length) animate();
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
    const target = cursor + direction;
    if (target < 0 || target > trace.length) return;
    if (motion.matches) seek(target);
    else animate(direction);
  }

  function toggle() {
    if (playing) seek(cursor);
    else {
      seek(cursor === trace.length ? 0 : cursor);
      playing = true;
      animate();
    }
  }

  button("play").addEventListener("click", toggle);
  button("previous").addEventListener("click", () => stepBy(-1));
  button("next").addEventListener("click", () => stepBy(1));
  button("reset").addEventListener("click", () => seek(0));
  timeline.addEventListener("input", () => seek(Number(timeline.value)));
  scroller.addEventListener("keydown", (event) => {
    const actions = {
      ArrowLeft: () => stepBy(-1),
      ArrowRight: () => stepBy(1),
      Home: () => seek(0),
      End: () => seek(trace.length),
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

  const editor = find(".knot-input");
  const periodField = find(".knot-period");
  const preset = find(".knot-example");
  function configure() {
    const check = api.validate(editor.value, periodField.value);
    editor.setAttribute("aria-invalid", String(!check.validInput));
    periodField.max = Math.max(1, editor.value.length);
    periodField.setAttribute("aria-invalid", String(!check.validPeriod));
    valid = check.valid;
    if (!valid) {
      seek(0);
      status.textContent = check.error;
      button("play").disabled = true;
      button("next").disabled = true;
      timeline.disabled = true;
      return;
    }
    const unchanged = input === editor.value && period === check.period;
    api.setModel(editor.value, check.period)();
    if (unchanged) {
      button("play").disabled = false;
      timeline.disabled = false;
      seek(0);
    }
  }
  preset.addEventListener("change", () => {
    if (preset.value === "") return;
    const ex = api.examples[Number(preset.value)];
    if (!ex) return;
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
    valid = true;
    input = model.input;
    period = model.period;
    trace = api.trace(mode, input, period);
    editor.value = input;
    editor.setAttribute("aria-invalid", "false");
    periodField.max = Math.max(1, input.length);
    periodField.value = period;
    periodField.setAttribute("aria-invalid", "false");
    preset.value = api.presetIndex(input, period);
    button("play").disabled = false;
    timeline.disabled = false;
    seek(0);
  })();
}

function mountTiler(root, id, api) {
  const motion = window.matchMedia("(prefers-reduced-motion: reduce)");
  const diagramHeight = 226;

  root.innerHTML = `
    <div class="knot-fields">
      <label>Example <select class="knot-example"><option value="">Custom</option>
        ${api.examples.map((ex, i) => `<option value="${i}">${ex.name}</option>`).join("")}
      </select></label>
      <label>Input <input class="knot-input" type="text" maxlength="${api.maxInputLength}" spellcheck="false"
        autocomplete="off" autocapitalize="off" aria-describedby="knot-help-${id}"></label>
      <small id="knot-help-${id}">Enumerates candidates from "roygbv" (up to 300 steps).</small>
    </div>
    <div class="knot-diagram">
      <svg class="knot-labels" width="66" height="${diagramHeight}" aria-hidden="true">
        <text x="9" y="${inputY}">target</text>
        <text x="9" y="${resultY}">cycled</text>
        <text x="9" y="${aliasY}">cand</text>
      </svg>
      <div class="knot-scroll" tabindex="0" role="region" aria-label="Scrollable candidate diagram" aria-keyshortcuts="ArrowLeft ArrowRight Home End Space">
        <svg class="knot-grid" height="${diagramHeight}" role="img"></svg>
      </div>
    </div>
    <div class="knot-controls">
      <button type="button" data-action="play">Play</button>
      <button type="button" data-action="reset">Reset</button>
      <label class="knot-speed">Speed <select aria-label="Playback speed">
        <option value="0.5">½×</option><option value="1" selected>1×</option><option value="2">2×</option><option value="4">4×</option>
      </select></label>
      <div class="knot-timeline">
        <button type="button" data-action="previous" aria-label="Previous candidate" title="Previous candidate">←</button>
        <input type="range" min="1" aria-label="Candidate step">
        <button type="button" data-action="next" aria-label="Next candidate" title="Next candidate">→</button>
        <output></output>
      </div>
    </div>
    <div class="knot-description">
      <div><code class="knot-reduction"></code><p class="knot-status" role="status"></p></div>
    </div>`;

  const find = (selector) => root.querySelector(selector);
  const grid = find(".knot-grid");
  const scroller = find(".knot-scroll");
  const timeline = find(".knot-timeline input");
  const counter = find(".knot-timeline output");
  const status = find(".knot-status");
  const equation = find(".knot-reduction");
  const button = (action) => find(`[data-action="${action}"]`);
  const editor = find(".knot-input");
  const preset = find(".knot-example");

  let input = "";
  let syncedPeriod = 1;
  let result = { steps: [], found: false, truncated: false };
  let cursor = 1;
  let playing = false;
  let timer = null;
  let valid = true;

  function cell(index, y, value, stateClass) {
    return `<g class="knot-cell ${api.tone(value)} ${stateClass}" transform="translate(${x(index)} ${y})">
      <rect x="-14" y="-14" width="28" height="28"/>
      <text class="knot-value" y="1">${value}</text>
      <text class="knot-index" y="24">${index}</text>
    </g>`;
  }

  function render() {
    const steps = result.steps;
    const step = steps[cursor - 1];
    const width = Math.max(1, input.length) * pitch;
    grid.setAttribute("width", width);
    grid.setAttribute("viewBox", `0 0 ${width} ${diagramHeight}`);
    timeline.min = steps.length ? 1 : 0;
    timeline.max = steps.length;
    timeline.value = steps.length ? cursor : 0;
    counter.value = `${steps.length ? cursor : 0} / ${steps.length}`;
    button("play").textContent = playing ? "Pause" : "Play";
    button("previous").disabled = !valid || cursor <= 1;
    button("next").disabled = !valid || cursor >= steps.length;
    button("reset").disabled = !valid || cursor <= 1;

    if (!step) {
      grid.innerHTML = "";
      equation.textContent = "";
      return;
    }

    const checks = step.checks;
    const mismatchIdx = step.matched ? -1 : checks.length - 1;
    const topCells = Array.from(input, (ch, i) => {
      const state =
        i < checks.length
          ? checks[i].matched
            ? "tiler-match"
            : "tiler-mismatch"
          : "tiler-unreached";
      return cell(i, inputY, ch, state);
    }).join("");
    const candCells = Array.from(step.candidate, (ch, i) =>
      cell(i, aliasY, ch, "tiler-seed"),
    ).join("");
    const cycledCells = Array.from(input, (_, i) => {
      if (i < checks.length) {
        const c = checks[i];
        return cell(
          i,
          resultY,
          c.tile,
          c.matched ? "tiler-match" : "tiler-mismatch",
        );
      }
      return cell(i, resultY, "·", "pending");
    }).join("");
    const colHighlight =
      mismatchIdx >= 0
        ? `<rect class="knot-column knot-column-mismatch" x="${x(mismatchIdx) - 18}" y="3" width="36" height="${resultY + 28}"/>`
        : "";
    grid.innerHTML = `${colHighlight}${topCells}${cycledCells}${candCells}`;
    equation.textContent = `candidate #${step.number} (length ${step.tileLength}): "${step.candidate}"`;
    if (step.matched) {
      status.textContent = `Match! "${step.candidate}" tiles "${input}".`;
    } else if (cursor === steps.length && result.truncated) {
      status.textContent = `Mismatch at index ${mismatchIdx}. Stopped after ${steps.length} candidates.`;
    } else {
      const c = checks[mismatchIdx];
      status.textContent = `Mismatch at index ${mismatchIdx}: '${c.tile}' ≠ '${c.target}'.`;
    }
  }

  function stop() {
    if (timer !== null) clearTimeout(timer);
    timer = null;
    playing = false;
  }

  function seek(next) {
    stop();
    cursor = Math.max(1, Math.min(next, result.steps.length));
    render();
  }

  function tick() {
    if (!playing || cursor >= result.steps.length) {
      stop();
      render();
      return;
    }
    cursor += 1;
    render();
    if (cursor < result.steps.length) {
      const speed = Number(find(".knot-speed select").value);
      const delay = (motion.matches ? 240 : 110) / speed;
      timer = setTimeout(tick, delay);
    } else {
      stop();
      render();
    }
  }

  function toggle() {
    if (playing) {
      stop();
      render();
    } else if (result.steps.length > 0) {
      if (cursor >= result.steps.length) cursor = 1;
      playing = true;
      render();
      const speed = Number(find(".knot-speed select").value);
      timer = setTimeout(tick, (motion.matches ? 240 : 110) / speed);
    }
  }

  button("play").addEventListener("click", toggle);
  button("previous").addEventListener("click", () => seek(cursor - 1));
  button("next").addEventListener("click", () => seek(cursor + 1));
  button("reset").addEventListener("click", () => seek(1));
  timeline.addEventListener("input", () => seek(Number(timeline.value)));
  scroller.addEventListener("keydown", (event) => {
    const actions = {
      ArrowLeft: () => seek(cursor - 1),
      ArrowRight: () => seek(cursor + 1),
      Home: () => seek(1),
      End: () => seek(result.steps.length),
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

  function configure() {
    const nextPeriod = Math.max(
      1,
      Math.min(syncedPeriod, editor.value.length || 1),
    );
    const check = api.validate(editor.value, String(nextPeriod));
    editor.setAttribute("aria-invalid", String(!check.validInput));
    valid = check.validInput;
    if (!valid) {
      stop();
      status.textContent = check.error;
      button("play").disabled = true;
      button("next").disabled = true;
      timeline.disabled = true;
      return;
    }
    const unchanged = input === editor.value;
    api.setModel(editor.value, check.period)();
    if (unchanged) {
      button("play").disabled = false;
      timeline.disabled = false;
      seek(1);
    }
  }

  preset.addEventListener("change", () => {
    if (preset.value === "") return;
    const ex = api.examples[Number(preset.value)];
    if (!ex) return;
    editor.value = ex.input;
    syncedPeriod = ex.period;
    configure();
  });
  editor.addEventListener("input", () => {
    preset.value = "";
    configure();
  });

  api.subscribe((model) => () => {
    valid = true;
    input = model.input;
    syncedPeriod = model.period;
    result = api.traceTiler(input);
    editor.value = input;
    editor.setAttribute("aria-invalid", "false");
    preset.value = api.presetIndex(input, syncedPeriod);
    button("play").disabled = false;
    timeline.disabled = false;
    seek(1);
  })();
}
