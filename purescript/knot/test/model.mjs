// Run with Node and the path to the compiled Knot/index.js.
import assert from "node:assert/strict";
import { spawnSync } from "node:child_process";
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

const { trace } = await import(pathToFileURL(resolve(process.argv[2])).href);
const fused = trace("fused");
const sample = "?g?rgy?g?rgb";
const expectedOutput = "?g?rgyrgyrg!";
const expectedRules = [
  "prefix",
  "prefix",
  "prefix",
  "unconstrained",
  "consistent",
  "unconstrained",
  "backfill",
  "consistent",
  "backfill",
  "consistent",
  "consistent",
  "conflict",
];
const main = fused(sample)(3);
assert.equal(main.length, 12);
for (let cursor = 0; cursor <= main.length; cursor++) {
  assert.equal(
    main
      .slice(0, cursor)
      .map((step) => step.output)
      .join(""),
    expectedOutput.slice(0, cursor),
  );
}
for (const [index, reduction] of main.entries()) {
  assert.deepEqual(reduction, {
    index,
    input: sample[index],
    feedback: index < 3 ? "" : expectedOutput[index - 3],
    output: expectedOutput[index],
    rule: expectedRules[index],
    conflict: index === 11,
  });
}
assert.equal(
  trace("compare")(sample)(3).some((step) => step.conflict),
  false,
);
assert.equal(trace("backfill")(sample)(3).at(-1).output, "b");
assert.equal(trace("backfill")(sample)(3).at(-1).conflict, true);
assert.deepEqual(
  fused("ab??????")(1).map((step) => step.output),
  ["a", "!"],
);
assert.equal(fused("?")(1)[0].rule, "prefix");
assert.equal(fused("??")(1)[1].rule, "backfill");

function compatible(input, period) {
  const residueClasses = Array.from({ length: period }, () => new Set());
  for (const [index, char] of [...input].entries()) {
    if (char !== "?") residueClasses[index % period].add(char);
  }
  return residueClasses.every((group) => group.size < 2);
}

let strings = [""];
const cases = [];
for (let size = 1; size <= 7; size++) {
  strings = strings.flatMap((prefix) =>
    [..."?ab"].map((char) => prefix + char),
  );
  for (const value of strings) {
    for (let period = 1; period <= size; period++) {
      const reductions = fused(value)(period);
      const accepted = compatible(value, period);
      assert.equal(!reductions.at(-1).conflict, accepted);
      assert.equal(
        reductions.length,
        Array.from({ length: size }, (_, i) => i + 1).find(
          (length) => !compatible(value.slice(0, length), period),
        ) ?? size,
      );
      cases.push({
        value,
        period,
        output: reductions.map((step) => step.output).join(""),
        accepted,
      });
    }
  }
}

// Use the published definition from the code sample the article includes.
// Recording each emitted character also checks that the two implementations
// stop at the same index.
const codeSample = readFileSync(
  new URL("../../../code-samples/misc/advent-knot.hs", import.meta.url),
  "utf8",
);
const definition = codeSample.match(/^(goodPrefixFinal ::[\s\S]+?)\n\n/m)[1];
const recursiveList = definition
  .replace(
    "goodPrefixFinal :: String -> String -> Bool",
    "result :: String -> String -> String",
  )
  .replace(
    "goodPrefixFinal prefix suffix = '!' `notElem` res",
    "result prefix suffix = res",
  );
const temporary = mkdtempSync(join(tmpdir(), "knot-model-"));
try {
  const source = join(temporary, "Main.hs");
  writeFileSync(
    source,
    `${definition}
${recursiveList}
main :: IO ()
main = interact (unlines . map check . lines)
  where
    check line = case words line of
      [k, input] ->
        let (prefix, suffix) = splitAt (read k) input
            (before, after) = break (== '!') (result prefix suffix)
        in show (goodPrefixFinal prefix suffix) ++ " " ++ before ++ take 1 after
      _ -> error "invalid test input"
`,
  );
  const execution = spawnSync("runghc", [source], {
    input: cases.map(({ value, period }) => `${period} ${value}`).join("\n"),
    encoding: "utf8",
  });
  assert.ifError(execution.error);
  assert.equal(execution.status, 0, execution.stderr);
  const results = execution.stdout.trim().split("\n");
  assert.equal(results.length, cases.length);
  cases.forEach(({ output, accepted }, i) =>
    assert.equal(results[i], `${accepted ? "True" : "False"} ${output}`),
  );
} finally {
  rmSync(temporary, { recursive: true, force: true });
}
console.log(
  `Passed ${cases.length} exhaustive cases against the residue-class oracle and Haskell.`,
);

// The tiler finds findTilerWild's answer in closed form; check it against
// actually enumerating allCandidates, including targets nothing can match.
const tiler = await import(
  pathToFileURL(resolve(process.argv[2], "../../Tiler/index.js")).href
);
const letters = Array.from(tiler.alphabet);
const layers = [[""]];
for (let k = 1; k <= 4; k++) {
  layers.push(layers[k - 1].flatMap((p) => letters.map((c) => p + c)));
}
let tilerCases = 0;
for (let n = 1; n <= 4; n++) {
  for (const target of layers[n].map((s) =>
    Array.from(s, (c) => "rbx?"[letters.indexOf(c) % 4]).join(""),
  )) {
    const compatible = (tile) =>
      Array.from(target).every((t, i) => t === "?" || t === tile[i % tile.length]);
    const brute =
      layers
        .slice(1, n + 1)
        .flat()
        .find(compatible) ?? null;
    const closed = tiler.firstMatch(target);
    assert.equal(closed.value0 ?? null, brute, target);
    if (brute) assert.equal(tiler.checkCandidate(target)(brute).matched, true);
    tilerCases += 1;
  }
}
console.log(`Passed ${tilerCases} tiler targets against brute-force enumeration.`);
