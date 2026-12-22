// @ts-check

import * as assert from "node:assert";
import { Buffer } from "node:buffer";
import { execFileSync } from "node:child_process";
import * as fs from "node:fs/promises";
import * as path from "node:path";
import { setup } from "#dev/process";

const { execBuildOrThrow, execClean, node } = setup(import.meta.dirname);

/**
 * @typedef {{ line: number, column: number }} Position
 * @typedef {{
 *   generatedLine: number,
 *   generatedColumn: number,
 *   sourceIndex: number,
 *   originalLine: number,
 *   originalColumn: number,
 * }} Mapping
 * @typedef {{
 *   version: number,
 *   file: string,
 *   mappings: string,
 *   sourceRoot?: string,
 *   sources: string[],
 *   sourcesContent?: string[],
 * }} SourceMap
 */

const base64VlqChars =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

/** @param {string} segment */
function decodeVlq(segment) {
  const values = [];
  let value = 0;
  let shift = 0;

  for (const char of segment) {
    let digit = base64VlqChars.indexOf(char);
    assert.notEqual(digit, -1, `invalid base64 VLQ character: ${char}`);

    const continuation = (digit & 32) !== 0;
    digit &= 31;
    value += digit << shift;

    if (continuation) {
      shift += 5;
    } else {
      values.push(value & 1 ? -(value >> 1) : value >> 1);
      value = 0;
      shift = 0;
    }
  }

  return values;
}

/** @param {string} mappings */
function decodeMappings(mappings) {
  /** @type {Mapping[]} */
  const decoded = [];
  let previousSource = 0;
  let previousOriginalLine = 0;
  let previousOriginalColumn = 0;

  mappings.split(";").forEach((line, generatedLine) => {
    let previousGeneratedColumn = 0;

    for (const segment of line.split(",")) {
      if (segment === "") {
        continue;
      }

      const fields = decodeVlq(segment);
      previousGeneratedColumn += fields[0];

      if (fields.length >= 4) {
        previousSource += fields[1];
        previousOriginalLine += fields[2];
        previousOriginalColumn += fields[3];
        decoded.push({
          generatedLine,
          generatedColumn: previousGeneratedColumn,
          sourceIndex: previousSource,
          originalLine: previousOriginalLine,
          originalColumn: previousOriginalColumn,
        });
      }
    }
  });

  return decoded;
}

/**
 * @param {string} content
 * @param {string} token
 * @returns {Position[]}
 */
function findTokenPositions(content, token) {
  return content.split(/\r?\n/).flatMap((line, lineIndex) => {
    const positions = [];
    let column = line.indexOf(token);

    while (column !== -1) {
      positions.push({ line: lineIndex, column });
      column = line.indexOf(token, column + token.length);
    }

    return positions;
  });
}

/**
 * @param {string} content
 * @param {string} token
 */
function findSingleTokenPosition(content, token) {
  const positions = findTokenPositions(content, token);
  assert.equal(positions.length, 1, `${token} should appear exactly once`);
  return positions[0];
}

/** @param {string} filename */
async function fileExists(filename) {
  try {
    await fs.access(filename);
    return true;
  } catch {
    return false;
  }
}

/**
 * @param {string} js
 * @param {string} filename
 * @returns {SourceMap}
 */
function mapFromInlineComment(js, filename) {
  const match = js.match(
    /\/\/# sourceMappingURL=data:application\/json;base64,([A-Za-z0-9+/=]+)\s*$/,
  );
  assert.ok(match, `${filename} should include an inline source map`);
  return JSON.parse(Buffer.from(match[1], "base64").toString("utf8"));
}

const moduleNames = ["Demo", "Helper", "Branches"];
const outputFilenames = moduleNames.flatMap(moduleName => [
  `${moduleName}.cjs`,
  `${moduleName}.mjs`,
]);

const demoSourcePath = path.join(import.meta.dirname, "src", "Demo.res");
const demoSource = await fs.readFile(demoSourcePath, "utf8");
const helperSourcePath = path.join(import.meta.dirname, "src", "Helper.res");
const helperSource = await fs.readFile(helperSourcePath, "utf8");
const branchesSourcePath = path.join(
  import.meta.dirname,
  "src",
  "Branches.res",
);
const branchesSource = await fs.readFile(branchesSourcePath, "utf8");
const configPath = path.join(import.meta.dirname, "rescript.json");
const originalConfig = await fs.readFile(configPath, "utf8");
const originalDebuggerPositions = findTokenPositions(demoSource, "debugger()");
assert.equal(originalDebuggerPositions.length, 2);
const originalRaiseErrorPositions = findTokenPositions(
  demoSource,
  "JsError.throwWithMessage",
);
// One call follows non-ASCII text on its line; columns count UTF-16 units.
assert.equal(originalRaiseErrorPositions.length, 3);
const recordSpreadBinding = "let updateSettings = base => ";
const recordSpreadBindingPosition = findSingleTokenPosition(
  demoSource,
  recordSpreadBinding,
);
// Both fields set on the copy map to the record expression
const originalFieldAssignmentPositions = Array.from({ length: 2 }, () => ({
  line: recordSpreadBindingPosition.line,
  column: recordSpreadBindingPosition.column + recordSpreadBinding.length,
}));
const originalPipeCallPositions = findTokenPositions(demoSource, "input->fn");
assert.equal(originalPipeCallPositions.length, 1);
const originalPatternBranchPositions = [
  findSingleTokenPosition(demoSource, "Int.toString(value)"),
  findSingleTokenPosition(demoSource, "Int.toString(left + right)"),
];
const originalHelperRaiseErrorPositions = findTokenPositions(
  helperSource,
  "JsError.throwWithMessage",
);
assert.equal(originalHelperRaiseErrorPositions.length, 1);
const originalHelperPipeCallPositions = findTokenPositions(
  helperSource,
  "value->fn",
);
assert.equal(originalHelperPipeCallPositions.length, 1);
const originalHelperPatternBranchPositions = [
  findSingleTokenPosition(helperSource, 'payload.label ++ ":empty"'),
  findSingleTokenPosition(helperSource, "Int.toString(count)"),
];

/** @param {unknown} sourceMap */
function configWithSourceMap(sourceMap) {
  const config = JSON.parse(originalConfig);
  config.sourceMap =
    typeof sourceMap === "object" && sourceMap !== null
      ? {
          ...config.sourceMap,
          ...sourceMap,
        }
      : sourceMap;
  return `${JSON.stringify(config, null, 2)}\n`;
}

function configWithoutSourceMap() {
  const config = JSON.parse(originalConfig);
  delete config.sourceMap;
  return `${JSON.stringify(config, null, 2)}\n`;
}

/** @param {string} mode */
function configWithMode(mode) {
  return configWithSourceMap({ mode });
}

async function removeGeneratedMapFiles() {
  for (const filename of outputFilenames) {
    await fs.rm(path.join(import.meta.dirname, "src", `${filename}.map`), {
      force: true,
    });
  }
}

/** @param {string} filename */
function moduleNameFromFilename(filename) {
  return filename.slice(0, filename.indexOf("."));
}

/** @param {string} filename */
function sourceMapFixture(filename) {
  switch (moduleNameFromFilename(filename)) {
    case "Demo":
      return {
        sourceName: "Demo.res",
        sourceContentMarker: "let add = (a, b)",
        raiseErrorPositions: originalRaiseErrorPositions,
        pipeCallPositions: originalPipeCallPositions,
        patternBranchPositions: originalPatternBranchPositions,
        debuggerPositions: originalDebuggerPositions,
        fieldAssignmentPositions: originalFieldAssignmentPositions,
      };
    case "Helper":
      return {
        sourceName: "Helper.res",
        sourceContentMarker: "let multiply = (left, right)",
        raiseErrorPositions: originalHelperRaiseErrorPositions,
        pipeCallPositions: originalHelperPipeCallPositions,
        patternBranchPositions: originalHelperPatternBranchPositions,
        debuggerPositions: [],
        fieldAssignmentPositions: [],
      };
    case "Branches":
      return {
        sourceName: "Branches.res",
        sourceContentMarker: "let area = s =>",
        raiseErrorPositions: [],
        pipeCallPositions: [],
        patternBranchPositions: [],
        debuggerPositions: [],
        fieldAssignmentPositions: [],
      };
    default:
      throw new Error(`Unknown source map fixture for ${filename}`);
  }
}

/**
 * @param {string} filename
 * @param {string} js
 * @param {SourceMap} map
 * @param {{ expectSourcesContent?: boolean, sourceRoot?: string }} [options]
 */
function assertSourceMap(filename, js, map, options = {}) {
  const { expectSourcesContent = true, sourceRoot = undefined } = options;
  const fixture = sourceMapFixture(filename);
  assert.equal(map.version, 3);
  assert.equal(map.file, filename);
  assert.ok(map.mappings.length > 0, `${filename}.map should include mappings`);
  if (sourceRoot === undefined) {
    assert.equal(
      map.sourceRoot,
      undefined,
      `${filename}.map should not include sourceRoot`,
    );
  } else {
    assert.equal(map.sourceRoot, sourceRoot);
  }
  assert.ok(
    map.sources.some(source => source.endsWith(fixture.sourceName)),
    `${filename}.map should include ${fixture.sourceName}, got ${map.sources.join(", ")}`,
  );
  if (expectSourcesContent) {
    assert.ok(
      map.sourcesContent?.some(content =>
        content.includes(fixture.sourceContentMarker),
      ),
      `${filename}.map should include source contents`,
    );
  } else {
    assert.equal(
      map.sourcesContent,
      undefined,
      `${filename}.map should not include source contents`,
    );
  }

  const generatedDebuggerPositions = findTokenPositions(js, "debugger");
  assert.equal(
    generatedDebuggerPositions.length,
    fixture.debuggerPositions.length,
  );

  const decodedMappings = decodeMappings(map.mappings);
  const generatedRaiseErrorPositions = findTokenPositions(
    js,
    "Stdlib_JsError.throwWithMessage",
  );
  assert.equal(
    generatedRaiseErrorPositions.length,
    fixture.raiseErrorPositions.length,
  );
  assert.deepEqual(
    generatedRaiseErrorPositions.map(position => {
      const mapping = decodedMappings.find(
        decoded =>
          decoded.generatedLine === position.line &&
          decoded.generatedColumn === position.column,
      );
      assert.ok(
        mapping,
        `${filename}.map should include an exact mapping for raiseError at ${position.line}:${position.column}`,
      );
      assert.ok(
        map.sources[mapping.sourceIndex].endsWith(fixture.sourceName),
        `${filename}.map raiseError mapping should point to ${fixture.sourceName}`,
      );
      return {
        line: mapping.originalLine,
        column: mapping.originalColumn,
      };
    }),
    fixture.raiseErrorPositions,
  );

  assert.deepEqual(
    findTokenPositions(js, "newrecord.").map(position => {
      const mapping = decodedMappings.find(
        decoded =>
          decoded.generatedLine === position.line &&
          decoded.generatedColumn === position.column,
      );
      assert.ok(
        mapping,
        `${filename}.map should include an exact mapping for the field assignment at ${position.line}:${position.column}`,
      );
      return { line: mapping.originalLine, column: mapping.originalColumn };
    }),
    fixture.fieldAssignmentPositions,
  );

  /** @type {[string, Position[]][]} */
  const mappedPositions = [
    ["pipe call", fixture.pipeCallPositions],
    ["pattern branch", fixture.patternBranchPositions],
  ];
  for (const [label, positions] of mappedPositions) {
    for (const position of positions) {
      const mapping = decodedMappings.find(
        decoded =>
          decoded.originalLine === position.line &&
          map.sources[decoded.sourceIndex].endsWith(fixture.sourceName),
      );
      assert.ok(
        mapping,
        `${filename}.map should include a ${label} mapping for ${fixture.sourceName}:${position.line}`,
      );
    }
  }

  const debuggerMappings = generatedDebuggerPositions.map(position => {
    const mapping = decodedMappings.find(
      decoded =>
        decoded.generatedLine === position.line &&
        decoded.generatedColumn === position.column,
    );
    assert.ok(
      mapping,
      `${filename}.map should include an exact mapping for debugger at ${position.line}:${position.column}`,
    );
    return mapping;
  });

  assert.deepEqual(
    debuggerMappings.map(mapping => ({
      line: mapping.originalLine,
      column: mapping.originalColumn,
    })),
    fixture.debuggerPositions,
  );
  assert.ok(
    debuggerMappings.every(mapping =>
      map.sources[mapping.sourceIndex].endsWith(fixture.sourceName),
    ),
    `${filename}.map debugger mappings should point to ${fixture.sourceName}`,
  );

  if (moduleNameFromFilename(filename) === "Branches") {
    assertBranchesSourceMap(filename, js, map, decodedMappings);
  }
}

/**
 * Look up the original position for a generated (0-based) line/column using
 * greatest-lower-bound or least-upper-bound bias, matching source-map consumers.
 * @param {Mapping[]} decodedMappings
 * @param {number} generatedLine
 * @param {number} generatedColumn
 * @param {"glb" | "lub"} bias
 * @returns {Mapping | undefined}
 */
function lookupOriginal(decodedMappings, generatedLine, generatedColumn, bias) {
  const onLine = decodedMappings
    .filter(m => m.generatedLine === generatedLine)
    .sort((a, b) => a.generatedColumn - b.generatedColumn);
  if (onLine.length === 0) {
    return undefined;
  }
  if (bias === "glb") {
    /** @type {Mapping | undefined} */
    let best;
    for (const m of onLine) {
      if (m.generatedColumn <= generatedColumn) {
        best = m;
      } else {
        break;
      }
    }
    return best;
  }
  return onLine.find(m => m.generatedColumn >= generatedColumn);
}

/**
 * @param {Mapping[]} decodedMappings
 * @param {number} generatedLine
 * @param {number} generatedColumn
 * @returns {Mapping | undefined}
 */
function lookupOriginalTryBoth(
  decodedMappings,
  generatedLine,
  generatedColumn,
) {
  let result = lookupOriginal(
    decodedMappings,
    generatedLine,
    generatedColumn,
    "glb",
  );
  if (!result) {
    result = lookupOriginal(
      decodedMappings,
      generatedLine,
      generatedColumn,
      "lub",
    );
  }
  const atZero = lookupOriginal(decodedMappings, generatedLine, 0, "glb");
  if (atZero && result && atZero.originalLine > result.originalLine) {
    result = atZero;
  }
  return result;
}

/**
 * @param {string} filename
 * @param {string} js
 * @param {SourceMap} map
 * @param {Mapping[]} decodedMappings
 */
function assertBranchesSourceMap(filename, js, map, decodedMappings) {
  // 1. Round-trip markers: every constant/string arm marker resolves to its
  // exact original line & column and reverse lookup includes the generated pos.
  const armMarkers = [
    '"arm_label_empty"',
    '"arm_label_unknown"',
    '"arm_label_circle"',
    '"arm_label_polygon"',
    '"arm_inter_empty"',
    '"arm_inter_circle"',
    '"arm_inter_rect"',
    '"arm_inter_square"',
    '"arm_inter_unknown"',
    '"arm_classify_zero"',
    '"arm_classify_neg"',
    '"arm_classify_big"',
    '"arm_classify_small"',
    '"arm_lst_nil"',
    '"arm_lst_one"',
    '"arm_lst_pair"',
    '"arm_lst_many"',
    '"arm_str_a"',
    '"arm_str_b"',
    '"arm_str_default"',
    '"arm_tup_tt"',
    '"arm_tup_tf"',
    '"arm_tup_f"',
    '"arm_if_a"',
    '"arm_if_b"',
    '"arm_if_c"',
    '"arm_ternary_t"',
    '"arm_ternary_f"',
    '"arm_or_none"',
    '"arm_or_circle"',
    '"arm_or_box"',
  ];

  // Folded multi-line let arms map to the arm body start (`let msg = ...`).
  for (const marker of ['"arm_ml_empty"', '"arm_ml_unknown"']) {
    const origLine = findSingleTokenPosition(branchesSource, marker).line;
    const genPos = findSingleTokenPosition(js, marker);
    const mapping = lookupOriginal(
      decodedMappings,
      genPos.line,
      genPos.column,
      "glb",
    );
    assert.ok(mapping, `${filename}.map should map ${marker}`);
    assert.equal(
      mapping.originalLine,
      origLine,
      `${filename}.map ${marker} should map to arm body line ${origLine}`,
    );
  }

  for (const marker of armMarkers) {
    const origPos = findSingleTokenPosition(branchesSource, marker);
    const genPositions = findTokenPositions(js, marker);
    assert.ok(
      genPositions.length >= 1,
      `${filename} should contain marker ${marker}`,
    );
    for (const genPos of genPositions) {
      const mapping = lookupOriginal(
        decodedMappings,
        genPos.line,
        genPos.column,
        "glb",
      );
      assert.ok(
        mapping,
        `${filename}.map should map ${marker} at ${genPos.line}:${genPos.column}`,
      );
      assert.ok(
        map.sources[mapping.sourceIndex].endsWith("Branches.res"),
        `${filename}.map ${marker} should point to Branches.res`,
      );
      assert.equal(
        mapping.originalLine,
        origPos.line,
        `${filename}.map ${marker} should map to original line ${origPos.line}, got ${mapping.originalLine}`,
      );
      assert.equal(
        mapping.originalColumn,
        origPos.column,
        `${filename}.map ${marker} should map to original column ${origPos.column}, got ${mapping.originalColumn}`,
      );

      // Reverse lookup: original position must include this generated position.
      const reverseMatches = decodedMappings.filter(
        m =>
          m.originalLine === origPos.line &&
          m.originalColumn === origPos.column &&
          map.sources[m.sourceIndex].endsWith("Branches.res"),
      );
      assert.ok(
        reverseMatches.some(
          m =>
            m.generatedLine === genPos.line &&
            m.generatedColumn === genPos.column,
        ),
        `${filename}.map reverse lookup for ${marker} (${origPos.line}:${origPos.column}) should include ${genPos.line}:${genPos.column}`,
      );
    }
  }

  // 2. Containment: dispatch tests & shared destructuring must point to the
  // enclosing switch/if or guard, never into a sibling arm.
  const optSwitchLine = findSingleTokenPosition(
    branchesSource,
    "switch o {",
  ).line;
  const optNoneLine = findSingleTokenPosition(
    branchesSource,
    "| None => -1",
  ).line;
  const optSomeNoneLine = findSingleTokenPosition(
    branchesSource,
    "| Some(None) => 0",
  ).line;

  const optUndefinedPos = findSingleTokenPosition(js, "if (o === undefined)");
  const optUndefinedMapping = lookupOriginal(
    decodedMappings,
    optUndefinedPos.line,
    optUndefinedPos.column,
    "glb",
  );
  assert.ok(optUndefinedMapping);
  assert.equal(
    optUndefinedMapping.originalLine,
    optSwitchLine,
    `${filename}: opt dispatch "o === undefined" should map to switch o (line ${optSwitchLine}), not a sibling arm`,
  );

  const valFromOptionPos = findTokenPositions(
    js,
    "Primitive_option.valFromOption(o)",
  );
  assert.ok(valFromOptionPos.length >= 1);
  for (const pos of valFromOptionPos) {
    const m = lookupOriginal(decodedMappings, pos.line, pos.column, "glb");
    assert.ok(m);
    assert.equal(
      m.originalLine,
      optSwitchLine,
      `${filename}: shared Primitive_option.valFromOption(o) should map to switch o (line ${optSwitchLine})`,
    );
  }

  const optReturnNeg1 = findSingleTokenPosition(js, "return -1;");
  const optReturnNeg1Map = lookupOriginal(
    decodedMappings,
    optReturnNeg1.line,
    optReturnNeg1.column,
    "glb",
  );
  assert.ok(optReturnNeg1Map);
  assert.equal(
    optReturnNeg1Map.originalLine,
    optNoneLine,
    `${filename}: "return -1;" should map to "| None => -1"`,
  );

  const optReturn0 = findSingleTokenPosition(js, "return 0;");
  const optReturn0Map = lookupOriginal(
    decodedMappings,
    optReturn0.line,
    optReturn0.column,
    "glb",
  );
  assert.ok(optReturn0Map);
  assert.equal(
    optReturn0Map.originalLine,
    optSomeNoneLine,
    `${filename}: "return 0;" should map to "| Some(None) => 0"`,
  );

  // Variable-returning arm: `| None => fallback`
  const fallbackArmLine = findSingleTokenPosition(
    branchesSource,
    "| None => fallback",
  ).line;
  const returnFallbackPos = findSingleTokenPosition(js, "return fallback;");
  const returnFallbackMap = lookupOriginal(
    decodedMappings,
    returnFallbackPos.line,
    returnFallbackPos.column,
    "glb",
  );
  assert.ok(returnFallbackMap);
  assert.equal(
    returnFallbackMap.originalLine,
    fallbackArmLine,
    `${filename}: "return fallback;" should map to "| None => fallback"`,
  );

  // Guard expressions map to their own guard line, not sibling arms.
  const guardNegLine = findSingleTokenPosition(
    branchesSource,
    "| n if n < 0 =>",
  ).line;
  const guardNegPos = findSingleTokenPosition(js, "if (n < 0)");
  const guardNegMap = lookupOriginal(
    decodedMappings,
    guardNegPos.line,
    guardNegPos.column,
    "glb",
  );
  assert.ok(guardNegMap);
  assert.equal(
    guardNegMap.originalLine,
    guardNegLine,
    `${filename}: "if (n < 0)" should map to guard line ${guardNegLine}`,
  );

  const guardBigLine = findSingleTokenPosition(
    branchesSource,
    "| n if n > 100 =>",
  ).line;
  const guardBigPos = findSingleTokenPosition(js, "if (n > 100)");
  const guardBigMap = lookupOriginal(
    decodedMappings,
    guardBigPos.line,
    guardBigPos.column,
    "glb",
  );
  assert.ok(guardBigMap);
  assert.equal(
    guardBigMap.originalLine,
    guardBigLine,
    `${filename}: "if (n > 100)" should map to guard line ${guardBigLine}`,
  );

  // Guard-raise branches: arms next to a raising arm keep their own mappings.
  const guardRaiseIfElseLine = findSingleTokenPosition(
    branchesSource,
    "    fallbackVal",
  ).line;
  const guardRaiseIfReturnPos = findSingleTokenPosition(
    js,
    "return fallbackVal;",
  );
  const guardRaiseIfReturnMap = lookupOriginal(
    decodedMappings,
    guardRaiseIfReturnPos.line,
    guardRaiseIfReturnPos.column,
    "glb",
  );
  assert.ok(guardRaiseIfReturnMap);
  assert.equal(
    guardRaiseIfReturnMap.originalLine,
    guardRaiseIfElseLine,
    `${filename}: "return fallbackVal;" in guardRaiseIf should map to else branch line ${guardRaiseIfElseLine}`,
  );

  const guardRaiseSwitchNilLine = findSingleTokenPosition(
    branchesSource,
    "| list{} => accu",
  ).line;
  const guardRaisePairNilLine = findSingleTokenPosition(
    branchesSource,
    "| (list{}, list{}) => accu",
  ).line;
  const returnAccuPositions = findTokenPositions(js, "return accu;");
  assert.equal(
    returnAccuPositions.length,
    2,
    `${filename} should contain two "return accu;" statements`,
  );
  assert.deepEqual(
    returnAccuPositions.map(pos => {
      const m = lookupOriginal(decodedMappings, pos.line, pos.column, "glb");
      assert.ok(
        m,
        `${filename}: "return accu;" at ${pos.line}:${pos.column} should be mapped`,
      );
      return m.originalLine;
    }),
    [guardRaiseSwitchNilLine, guardRaisePairNilLine],
    `${filename}: "return accu;" in guardRaiseSwitch and guardRaisePair should map to their own arms`,
  );

  // Or-patterns binding payloads map to their arm/sub-pattern, not the enclosing switch/try.
  const orPayloadArmLine = findSingleTokenPosition(
    branchesSource,
    "| PA(n) | PB(n) => n",
  ).line;
  const returnX0Pos = findSingleTokenPosition(js, "return x._0;");
  const returnX0Map = lookupOriginal(
    decodedMappings,
    returnX0Pos.line,
    returnX0Pos.column,
    "glb",
  );
  assert.ok(returnX0Map);
  assert.equal(
    returnX0Map.originalLine,
    orPayloadArmLine,
    `${filename}: "return x._0;" in orPatternPayload should map to "| PA(n) | PB(n) => n"`,
  );

  const tryOrALine = findSingleTokenPosition(
    branchesSource,
    "| OrExnA(x, _)",
  ).line;
  const tryOrBLine = findSingleTokenPosition(
    branchesSource,
    "| OrExnB(x, _) => x",
  ).line;
  const returnExn1Pos = findSingleTokenPosition(js, "return exn._1;");
  const returnExn1Map = lookupOriginal(
    decodedMappings,
    returnExn1Pos.line,
    returnExn1Pos.column,
    "glb",
  );
  assert.ok(returnExn1Map);
  assert.equal(
    returnExn1Map.originalLine,
    tryOrALine,
    `${filename}: "return exn._1;" in tryOrPatternPayload should map to "| OrExnA(x, _)"`,
  );
  const returnExn10Pos = findSingleTokenPosition(js, "return exn._1[0];");
  const returnExn10Map = lookupOriginal(
    decodedMappings,
    returnExn10Pos.line,
    returnExn10Pos.column,
    "glb",
  );
  assert.ok(returnExn10Map);
  assert.equal(
    returnExn10Map.originalLine,
    tryOrBLine,
    `${filename}: "return exn._1[0];" in tryOrPatternPayload should map to "| OrExnB(x, _) => x"`,
  );

  // Shared destructured field alias (`Pfield` relocated to `switch_loc`) must
  // not override the arm's more specific `body_loc`.
  const sharedFieldArmLine = findSingleTokenPosition(
    branchesSource,
    "| Branch(Leaf, nodeVal, _) => nodeVal",
  ).line;
  const returnT1Pos = findSingleTokenPosition(js, "return t._1;");
  const returnT1Map = lookupOriginal(
    decodedMappings,
    returnT1Pos.line,
    returnT1Pos.column,
    "glb",
  );
  assert.ok(returnT1Map);
  assert.equal(
    returnT1Map.originalLine,
    sharedFieldArmLine,
    `${filename}: "return t._1;" in sharedFieldReturn should map to "| Branch(Leaf, nodeVal, _) => nodeVal"`,
  );

  // Collapsed duplicate-arm branch must map to its arm rather than `switch`.
  const collapsedSwitchLine = findSingleTokenPosition(
    branchesSource,
    "let collapsedDuplicateArm = x =>",
  ).line;
  const collapsedPa32Line = findSingleTokenPosition(
    branchesSource,
    "| PA(32) => 44",
  ).line;
  const collapsedPaAnyLine = findSingleTokenPosition(
    branchesSource,
    "| PA(_) => 44",
  ).line;
  const return44Pos = findSingleTokenPosition(js, "return 44;");
  const return44Map = lookupOriginal(
    decodedMappings,
    return44Pos.line,
    return44Pos.column,
    "glb",
  );
  assert.ok(return44Map);
  assert.ok(
    return44Map.originalLine === collapsedPa32Line ||
      return44Map.originalLine === collapsedPaAnyLine,
    `${filename}: "return 44;" in collapsedDuplicateArm should map to a PA arm (got line ${return44Map.originalLine}, switch at ${collapsedSwitchLine + 1})`,
  );

  // Tail-position `&&` and `||` preserve `prim_info.loc` on short-circuit arms
  // (using the decision start line on multiline operands).
  const tailAndLine = findSingleTokenPosition(
    branchesSource,
    "let tailAnd = (a, b) => a > 0 && b > 0",
  ).line;
  const tailAndMultiFirstLine = findSingleTokenPosition(
    branchesSource,
    "a > 10 &&",
  ).line;
  const returnFalsePositions = findTokenPositions(js, "return false;");
  assert.equal(
    returnFalsePositions.length,
    2,
    `${filename} should contain two "return false;" statements`,
  );
  assert.deepEqual(
    returnFalsePositions.map(pos => {
      const m = lookupOriginal(decodedMappings, pos.line, pos.column, "glb");
      assert.ok(m);
      return m.originalLine;
    }),
    [tailAndLine, tailAndMultiFirstLine],
    `${filename}: "return false;" in tailAnd and tailAndMulti should map to their decision lines`,
  );

  const tailOrLine = findSingleTokenPosition(
    branchesSource,
    "let tailOr = (a, b) => a > 0 || b > 0",
  ).line;
  const tailOrMultiFirstLine = findSingleTokenPosition(
    branchesSource,
    "a > 10 ||",
  ).line;
  const returnTruePositions = findTokenPositions(js, "return true;");
  assert.equal(
    returnTruePositions.length,
    2,
    `${filename} should contain two "return true;" statements`,
  );
  assert.deepEqual(
    returnTruePositions.map(pos => {
      const m = lookupOriginal(decodedMappings, pos.line, pos.column, "glb");
      assert.ok(m);
      return m.originalLine;
    }),
    [tailOrLine, tailOrMultiFirstLine],
    `${filename}: "return true;" in tailOr and tailOrMulti should map to their decision lines`,
  );

  // 3. Completeness: every line inside branch functions (including dispatch,
  // arms, returns, cases, default, break, and closing braces) is mapped.
  const jsLines = js.split(/\r?\n/);
  const mappedLines = new Set(decodedMappings.map(m => m.generatedLine));
  let currentFn = "";
  for (let lineIdx = 0; lineIdx < jsLines.length; lineIdx++) {
    const line = jsLines[lineIdx];
    const fnMatch = line.match(/^function (\w+)\(/);
    if (fnMatch) {
      currentFn = fnMatch[1];
    }
    if (currentFn !== "" && line.trim() !== "") {
      // Outside branches, unboxed `let acc = 0.0;` / `return acc;` in
      // `imperativeSwitch` are bare Llet/Lvar leaves, multi-line exception
      // object literals have inner fields, and `try`/`catch` boilerplate lines
      // carry no branch location; every branch and arm line must be mapped.
      const trimmed = line.trim();
      const isBareRefLeaf =
        currentFn === "imperativeSwitch" &&
        (trimmed === "let acc = 0.0;" || trimmed === "return acc;");
      const isExnLiteralLine =
        trimmed === 'RE_EXN_ID: "Not_found",' ||
        trimmed === "Error: new Error()" ||
        trimmed === "};";
      const isTryBoilerplate =
        currentFn === "tryOrPatternPayload" &&
        (trimmed === "try {" ||
          trimmed === "} catch (raw_exn) {" ||
          trimmed.startsWith("let exn = Primitive_exceptions.") ||
          line === "  }");
      if (!isBareRefLeaf && !isExnLiteralLine && !isTryBoilerplate) {
        assert.ok(
          mappedLines.has(lineIdx),
          `${filename}:${lineIdx + 1} (${currentFn}) should have at least one source map mapping: ${line}`,
        );
      }
    }
    if (currentFn !== "" && line === "}") {
      currentFn = "";
    }
  }
}

/** @param {string} js */
function stripSourceMappingUrl(js) {
  return js.replace(/\/\/# sourceMappingURL=[^\n]*\n?$/, "");
}

/** @param {Map<string, string>} defaultOutput */
async function assertLinkedOutput(defaultOutput) {
  await fs.writeFile(configPath, configWithMode("linked"));
  await execBuildOrThrow();

  for (const filename of outputFilenames) {
    const jsPath = path.join(import.meta.dirname, "src", filename);
    const mapPath = `${jsPath}.map`;

    const js = await fs.readFile(jsPath, "utf8");
    if (filename.startsWith("Demo.")) {
      assert.match(
        js,
        /\/\* @__PURE__ \*\/Primitive_exceptions\.create/,
        `${filename} should preserve real JS comments while source maps are enabled`,
      );
    }
    assert.match(
      js,
      new RegExp(`//# sourceMappingURL=${filename.replace(".", "\\.")}\\.map`),
    );
    assert.equal(
      stripSourceMappingUrl(js),
      defaultOutput.get(filename),
      `${filename} JS output should be byte-identical to source maps disabled`,
    );

    assertSourceMap(
      filename,
      js,
      JSON.parse(await fs.readFile(mapPath, "utf8")),
    );
  }

  await assertNodeStackTraceUsesSourceMap();
  await assertNodeV8CoverageUsesSourceMap();
}

async function assertNodeV8CoverageUsesSourceMap() {
  const covDir = path.join(import.meta.dirname, ".v8-coverage-tmp");
  const driverPath = path.join(import.meta.dirname, ".v8-coverage-driver.mjs");
  const branchesJsPath = path.join(import.meta.dirname, "src", "Branches.mjs");
  const branchesMapPath = `${branchesJsPath}.map`;

  await fs.rm(covDir, { recursive: true, force: true });
  await fs.mkdir(covDir, { recursive: true });
  await fs.writeFile(
    driverPath,
    `
    import * as Branches from "./src/Branches.mjs";
    Branches.area({ TAG: "Circle", _0: 2.0 });
    Branches.label({ TAG: "Circle", _0: 2.0 });
    Branches.interleaved({ TAG: "Circle", _0: 2.0 });
    Branches.opt(5);
    Branches.str("a");
    Branches.ifChain(true, false);
    Branches.imperativeSwitch({ TAG: "Circle", _0: 2.0 });
    Branches.multilineSwitch({ TAG: "Circle", _0: 2.0 });
    Branches.lstRef(0, { contents: -1 });
    Branches.lstRefPair({ hd: 1, tl: { hd: 2, tl: 0 } }, { contents: -1 });
    try { Branches.guardRaiseIf(true, 1); } catch {}
    try { Branches.guardRaiseSwitch(0, { hd: 1, tl: 0 }); } catch {}
    try { Branches.guardRaisePair(0, 0, { hd: 1, tl: 0 }); } catch {}
    Branches.orPatternPayload("PC");
    Branches.tryOrPatternPayload(() => {
      throw { RE_EXN_ID: Branches.OrExnA, _1: 7, _2: 8 };
    });
    Branches.sharedFieldReturn(0, "Leaf");
    Branches.sharedFieldReturn(0, "Leaf");
    Branches.sharedFieldReturn(0, {
      TAG: "Branch",
      _0: { TAG: "Branch", _0: "Leaf", _1: 1, _2: "Leaf" },
      _1: 2,
      _2: "Leaf",
    });
    Branches.collapsedDuplicateArm("PC");
    Branches.tailAnd(1, 2);
    Branches.tailOr(0, 1);
    Branches.tailAndMulti(11, 21);
    Branches.tailOrMulti(0, 31);
    Branches.reorderedPolyVar("B");
  `,
  );

  try {
    execFileSync(process.execPath, [driverPath], {
      cwd: import.meta.dirname,
      env: { ...process.env, NODE_V8_COVERAGE: covDir },
      stdio: "pipe",
    });

    const covFiles = await fs.readdir(covDir);
    assert.ok(
      covFiles.length > 0,
      "NODE_V8_COVERAGE should emit coverage JSON",
    );
    const covJson = JSON.parse(
      await fs.readFile(path.join(covDir, covFiles[0]), "utf8"),
    );
    /** @type {{ url: string, functions: { functionName: string, ranges: { startOffset: number, endOffset: number, count: number }[] }[] } | undefined} */
    const scriptCov = covJson.result.find(
      /** @param {{ url: string }} entry */
      entry => entry.url.endsWith("/Branches.mjs"),
    );
    assert.ok(scriptCov, "V8 coverage should include Branches.mjs");

    const jsText = await fs.readFile(branchesJsPath, "utf8");
    /** @type {SourceMap} */
    const map = JSON.parse(await fs.readFile(branchesMapPath, "utf8"));
    const decoded = decodeMappings(map.mappings);

    /** @type {{ line: number, startCol: number, endCol: number }[]} */
    const jsLineInfos = [];
    let offset = 0;
    for (const [idx, lineStr] of jsText.split(/(?<=\r?\n)/u).entries()) {
      const nlMatch = lineStr.match(/\r?\n$/u);
      const nlLen = nlMatch ? nlMatch[0].length : 0;
      jsLineInfos.push({
        line: idx,
        startCol: offset,
        endCol: offset + lineStr.length - nlLen,
      });
      offset += lineStr.length;
    }

    /** @param {number} off */
    function offsetToGenLineCol(off) {
      for (const info of jsLineInfos) {
        if (off >= info.startCol && off <= info.endCol) {
          return { line: info.line, column: off - info.startCol };
        }
      }
      const last = jsLineInfos[jsLineInfos.length - 1];
      return { line: last.line, column: last.endCol - last.startCol };
    }

    /** @type {{ line: number, startCol: number, endCol: number, count: number }[]} */
    const resLineInfos = [];
    let resOffset = 0;
    for (const [idx, lineStr] of branchesSource
      .split(/(?<=\r?\n)/u)
      .entries()) {
      const nlMatch = lineStr.match(/\r?\n$/u);
      const nlLen = nlMatch ? nlMatch[0].length : 0;
      resLineInfos.push({
        line: idx,
        startCol: resOffset,
        endCol: resOffset + lineStr.length - nlLen,
        count: 1,
      });
      resOffset += lineStr.length;
    }

    /** @type {Map<string, { startLine: number, endLine: number, count: number }[]>} */
    const remappedByFn = new Map();
    const exercisedFns = new Set([
      "area",
      "label",
      "interleaved",
      "opt",
      "str",
      "ifChain",
      "imperativeSwitch",
      "multilineSwitch",
      "lstRef",
      "lstRefPair",
      "guardRaiseIf",
      "guardRaiseSwitch",
      "guardRaisePair",
      "orPatternPayload",
      "tryOrPatternPayload",
      "sharedFieldReturn",
      "collapsedDuplicateArm",
      "tailAnd",
      "tailOr",
      "tailAndMulti",
      "tailOrMulti",
      "reorderedPolyVar",
    ]);

    for (const fn of scriptCov.functions) {
      if (!exercisedFns.has(fn.functionName)) {
        continue;
      }
      const fnRanges = [];
      for (const range of fn.ranges) {
        const startGen = offsetToGenLineCol(range.startOffset);
        const endGen = offsetToGenLineCol(
          Math.max(range.startOffset, range.endOffset - 1),
        );
        const origStart = lookupOriginalTryBoth(
          decoded,
          startGen.line,
          startGen.column,
        );
        const origEnd = lookupOriginalTryBoth(
          decoded,
          endGen.line,
          endGen.column,
        );
        assert.ok(
          origStart && origEnd,
          `V8 range in ${fn.functionName} (${startGen.line}:${startGen.column}..${endGen.line}:${endGen.column}) should not be dropped`,
        );
        assert.ok(
          origStart.originalLine <= origEnd.originalLine,
          `V8 range in ${fn.functionName} should not invert original lines (${origStart.originalLine} > ${origEnd.originalLine})`,
        );
        fnRanges.push({
          startLine: origStart.originalLine,
          endLine: origEnd.originalLine,
          count: range.count,
        });

        // Apply v8-to-istanbul line-span rule to check multi-line arms & interleaved arms.
        const startInfo = resLineInfos[origStart.originalLine];
        const endInfo = resLineInfos[origEnd.originalLine];
        const origStartOff = Math.min(
          startInfo.startCol + origStart.originalColumn,
          startInfo.endCol,
        );
        const origEndOff = endInfo.endCol;
        for (const resLine of resLineInfos) {
          if (
            origStartOff <= resLine.startCol &&
            origEndOff >= resLine.endCol
          ) {
            resLine.count = range.count;
          }
        }
      }
      remappedByFn.set(fn.functionName, fnRanges);
    }

    // Verify unexecuted branches were detected and mapped to their arms.
    const optUncovered = (remappedByFn.get("opt") ?? []).filter(
      r => r.count === 0,
    );
    const optSomeNoneLine = findSingleTokenPosition(
      branchesSource,
      "| Some(None) => 0",
    ).line;
    const optNoneLine = findSingleTokenPosition(
      branchesSource,
      "| None => -1",
    ).line;
    assert.ok(
      optUncovered.some(r => r.startLine === optSomeNoneLine),
      "V8 coverage should detect uncovered Some(None) branch in opt",
    );
    assert.ok(
      optUncovered.some(r => r.startLine === optNoneLine),
      "V8 coverage should detect uncovered None branch in opt",
    );

    const strUncovered = (remappedByFn.get("str") ?? []).filter(
      r => r.count === 0,
    );
    const strBLine = findSingleTokenPosition(
      branchesSource,
      '"arm_str_b"',
    ).line;
    const strDefaultLine = findSingleTokenPosition(
      branchesSource,
      '"arm_str_default"',
    ).line;
    assert.ok(
      strUncovered.some(r => r.startLine === strBLine),
      'V8 coverage should detect uncovered "b" branch in str',
    );
    assert.ok(
      strUncovered.some(r => r.startLine === strDefaultLine),
      "V8 coverage should detect uncovered default branch in str",
    );

    const ifUncovered = (remappedByFn.get("ifChain") ?? []).filter(
      r => r.count === 0,
    );
    assert.ok(
      ifUncovered.length >= 1,
      "V8 coverage should detect uncovered else branch in ifChain",
    );

    // Interleaved switch: executed Circle arm must NOT be marked uncovered by
    // an unexecuted Empty/Unknown constant-tag dispatch block.
    const interCircleLine = findSingleTokenPosition(
      branchesSource,
      '"arm_inter_circle"',
    ).line;
    assert.equal(
      resLineInfos[interCircleLine].count,
      1,
      "Executed Circle arm in interleaved switch must stay covered",
    );

    // Multi-line switch: executed Circle body stays covered; unexecuted Rect &
    // Square body lines are marked uncovered (count = 0).
    const mlCircleLine = findSingleTokenPosition(
      branchesSource,
      '"arm_ml_circle:" ++ v',
    ).line;
    const mlRectLine = findSingleTokenPosition(
      branchesSource,
      "let a = w *. h",
    ).line;
    const mlSquareLine = findSingleTokenPosition(
      branchesSource,
      "let a = x *. x",
    ).line;
    assert.equal(
      resLineInfos[mlCircleLine].count,
      1,
      "Executed multiline Circle body line must stay covered",
    );
    assert.equal(
      resLineInfos[mlRectLine].count,
      0,
      "Unexecuted multiline Rect body line must be uncovered",
    );
    assert.equal(
      resLineInfos[mlSquareLine].count,
      0,
      "Unexecuted multiline Square body line must be uncovered",
    );

    // Non-tail list match with shared destructuring prologue (`let match = l.tl`):
    // executing only `list{}` must NOT mark the executed `list{}` arm uncovered.
    const lstRefNilLine = findSingleTokenPosition(
      branchesSource,
      "| list{} => out := 0",
    ).line;
    assert.equal(
      resLineInfos[lstRefNilLine].count,
      1,
      "Executed empty-list arm in non-tail lstRef must stay covered",
    );

    // Executing only the `list{x, y}` arm in `lstRefPair` must keep that arm
    // covered while reporting the unexecuted `list{}`, `list{x}`, and fallback
    // ref-assignment arms as uncovered (preserving Seq(_, Undefined) source_loc).
    const lstRefPairNilLine = findSingleTokenPosition(
      branchesSource,
      "| list{} => out := 100",
    ).line;
    const lstRefPairOneLine = findSingleTokenPosition(
      branchesSource,
      "| list{x} => out := x + 100",
    ).line;
    const lstRefPairTwoLine = findSingleTokenPosition(
      branchesSource,
      "| list{x, y} => out := x + y + 100",
    ).line;
    const lstRefPairManyLine = findSingleTokenPosition(
      branchesSource,
      "| list{_, _, ..._} => out := 199",
    ).line;
    assert.equal(
      resLineInfos[lstRefPairTwoLine].count,
      1,
      "Executed pair arm in lstRefPair must stay covered",
    );
    const lstRefPairUncovered = (remappedByFn.get("lstRefPair") ?? []).filter(
      r => r.count === 0,
    );
    for (const [label, line] of [
      ["list{}", lstRefPairNilLine],
      ["list{x}", lstRefPairOneLine],
      ["list{_, _, ..._}", lstRefPairManyLine],
    ]) {
      assert.ok(
        lstRefPairUncovered.some(r => r.startLine === line),
        `V8 coverage should detect uncovered ${label} ref-assignment arm in lstRefPair`,
      );
    }

    // Arms next to a raising arm: when the raising branch runs, the
    // fallthrough variable-returning arm must be detected as uncovered.
    const guardRaiseIfElseLine = findSingleTokenPosition(
      branchesSource,
      "    fallbackVal",
    ).line;
    assert.ok(
      (remappedByFn.get("guardRaiseIf") ?? []).some(
        r => r.count === 0 && r.startLine === guardRaiseIfElseLine,
      ),
      "V8 coverage should detect uncovered else arm in guardRaiseIf",
    );

    const guardRaiseSwitchNilLine = findSingleTokenPosition(
      branchesSource,
      "| list{} => accu",
    ).line;
    assert.ok(
      (remappedByFn.get("guardRaiseSwitch") ?? []).some(
        r => r.count === 0 && r.startLine === guardRaiseSwitchNilLine,
      ),
      "V8 coverage should detect uncovered list{} arm in guardRaiseSwitch",
    );

    const guardRaisePairNilLine = findSingleTokenPosition(
      branchesSource,
      "| (list{}, list{}) => accu",
    ).line;
    const guardRaisePairConsLine = findSingleTokenPosition(
      branchesSource,
      "| (list{a1, ..._}, list{a2, ..._}) => a1 + a2",
    ).line;
    const guardRaisePairUncovered = (
      remappedByFn.get("guardRaisePair") ?? []
    ).filter(r => r.count === 0);
    assert.ok(
      guardRaisePairUncovered.some(r => r.startLine === guardRaisePairNilLine),
      "V8 coverage should detect uncovered (list{}, list{}) arm in guardRaisePair",
    );
    assert.ok(
      guardRaisePairUncovered.some(r => r.startLine === guardRaisePairConsLine),
      "V8 coverage should detect uncovered cons-pair arm in guardRaisePair",
    );

    // Payload-binding or-patterns: unexecuted arm is detected as uncovered, and
    // in multi-line try/catch or-patterns executing OrExnA keeps OrExnA covered
    // while reporting OrExnB as uncovered.
    const orPayloadArmLine = findSingleTokenPosition(
      branchesSource,
      "| PA(n) | PB(n) => n",
    ).line;
    assert.ok(
      (remappedByFn.get("orPatternPayload") ?? []).some(
        r => r.count === 0 && r.startLine === orPayloadArmLine,
      ),
      "V8 coverage should detect uncovered PA(n) | PB(n) arm in orPatternPayload",
    );

    const tryOrALine = findSingleTokenPosition(
      branchesSource,
      "| OrExnA(x, _)",
    ).line;
    const tryOrBLine = findSingleTokenPosition(
      branchesSource,
      "| OrExnB(x, _) => x",
    ).line;
    assert.equal(
      resLineInfos[tryOrALine].count,
      1,
      "Executed OrExnA sub-pattern in tryOrPatternPayload must stay covered",
    );
    assert.ok(
      (remappedByFn.get("tryOrPatternPayload") ?? []).some(
        r => r.count === 0 && r.startLine === tryOrBLine,
      ),
      "V8 coverage should detect uncovered OrExnB sub-pattern in tryOrPatternPayload",
    );

    // Shared destructured field alias: executing Leaf and Branch(Branch(...))
    // must keep both executed arms covered while reporting Branch(Leaf, ...)
    // as uncovered.
    const sharedLeafLine = findSingleTokenPosition(
      branchesSource,
      "| Leaf => defaultVal",
    ).line;
    const sharedBranchLeafLine = findSingleTokenPosition(
      branchesSource,
      "| Branch(Leaf, nodeVal, _) => nodeVal",
    ).line;
    const sharedBranchOtherLine = findSingleTokenPosition(
      branchesSource,
      "| Branch(Branch(_, innerVal, _), nodeVal, _) => nodeVal + innerVal",
    ).line;
    assert.ok(
      resLineInfos[sharedLeafLine].count > 0,
      "Executed Leaf arm in sharedFieldReturn must stay covered",
    );
    assert.ok(
      resLineInfos[sharedBranchOtherLine].count > 0,
      "Executed Branch(left, ...) arm in sharedFieldReturn must stay covered",
    );
    assert.ok(
      (remappedByFn.get("sharedFieldReturn") ?? []).some(
        r => r.count === 0 && r.startLine === sharedBranchLeafLine,
      ),
      "V8 coverage should detect uncovered Branch(Leaf, nodeVal, _) arm in sharedFieldReturn",
    );

    // Collapsed duplicate-arm branch: unexecuted PA branch must map to PA arm,
    // leaving the executed PC arm covered.
    const collapsedPa32Line = findSingleTokenPosition(
      branchesSource,
      "| PA(32) => 44",
    ).line;
    const collapsedPaAnyLine = findSingleTokenPosition(
      branchesSource,
      "| PA(_) => 44",
    ).line;
    const collapsedPcLine = findSingleTokenPosition(
      branchesSource,
      "| PC => 46",
    ).line;
    assert.equal(
      resLineInfos[collapsedPcLine].count,
      1,
      "Executed PC arm in collapsedDuplicateArm must stay covered",
    );
    assert.ok(
      (remappedByFn.get("collapsedDuplicateArm") ?? []).some(
        r =>
          r.count === 0 &&
          (r.startLine === collapsedPa32Line ||
            r.startLine === collapsedPaAnyLine),
      ),
      "V8 coverage should detect uncovered collapsed PA arm in collapsedDuplicateArm",
    );

    // Multiline tail `&&` / `||`: unexecuted synthesized short-circuit arms
    // must NOT mark the executed second-operand line uncovered.
    const tailAndMultiSecondLine = findSingleTokenPosition(
      branchesSource,
      "b > 20",
    ).line;
    const tailOrMultiSecondLine = findSingleTokenPosition(
      branchesSource,
      "b > 30",
    ).line;
    assert.ok(
      resLineInfos[tailAndMultiSecondLine].count > 0,
      "Executed second operand line in tailAndMulti must stay covered",
    );
    assert.ok(
      resLineInfos[tailOrMultiSecondLine].count > 0,
      "Executed second operand line in tailOrMulti must stay covered",
    );

    // Reordered polymorphic-variant else-if chain (`#C`, `#B`, `#A` lowered as
    // `if B ... else if C ... else A`): executing `#B` must keep `#B` covered
    // and report `#A` uncovered rather than sweeping `#C..#A` over `#B`.
    const polyBLine = findSingleTokenPosition(
      branchesSource,
      "| #B => 201",
    ).line;
    const polyALine = findSingleTokenPosition(
      branchesSource,
      "| #A => 200",
    ).line;
    assert.ok(
      resLineInfos[polyBLine].count > 0,
      "Executed #B arm in reorderedPolyVar must stay covered",
    );
    assert.ok(
      (remappedByFn.get("reorderedPolyVar") ?? []).some(
        r => r.count === 0 && r.startLine === polyALine,
      ),
      "V8 coverage should detect uncovered #A arm in reorderedPolyVar",
    );
  } finally {
    await fs.rm(driverPath, { force: true });
    await fs.rm(covDir, { recursive: true, force: true });
  }
}

async function assertNodeStackTraceUsesSourceMap() {
  const stackTraceScriptPath = path.join(
    import.meta.dirname,
    ".source-map-stack-trace.cjs",
  );
  await fs.writeFile(
    stackTraceScriptPath,
    `
    const Demo = require("./src/Demo.cjs");
    Demo.unicodeCrash();
  `,
  );

  try {
    const { status, stderr } = await node("--enable-source-maps", [
      stackTraceScriptPath,
    ]);

    assert.notEqual(status, 0, "Node source map stack test should throw");
    assert.match(
      stderr,
      /Demo\.res:\d+:\d+/,
      `Node stack trace should point to Demo.res, got:\n${stderr}`,
    );
  } finally {
    await fs.rm(stackTraceScriptPath, { force: true });
  }
}

/** @param {Map<string, string>} defaultOutput */
async function assertHiddenOutput(defaultOutput) {
  const sourceRoot = "rescript://source-map-test/";
  await removeGeneratedMapFiles();
  await fs.writeFile(
    configPath,
    configWithSourceMap({ mode: "hidden", sourceRoot }),
  );
  await execBuildOrThrow();

  for (const filename of outputFilenames) {
    const jsPath = path.join(import.meta.dirname, "src", filename);
    const mapPath = `${jsPath}.map`;

    const js = await fs.readFile(jsPath, "utf8");
    assert.doesNotMatch(
      js,
      /\/\/# sourceMappingURL=/,
      `${filename} should not include a sourceMappingURL comment in hidden mode`,
    );
    assert.equal(
      js,
      defaultOutput.get(filename),
      `${filename} JS output in hidden mode should be byte-identical to source maps disabled`,
    );
    assert.ok(await fileExists(mapPath), `${filename}.map should exist`);
    assertSourceMap(
      filename,
      js,
      JSON.parse(await fs.readFile(mapPath, "utf8")),
      { sourceRoot },
    );
  }
}

async function assertDefaultOutput() {
  await fs.writeFile(configPath, configWithoutSourceMap());
  await execBuildOrThrow();

  const output = new Map();
  for (const filename of outputFilenames) {
    const jsPath = path.join(import.meta.dirname, "src", filename);
    const mapPath = `${jsPath}.map`;
    const js = await fs.readFile(jsPath, "utf8");

    assert.doesNotMatch(
      js,
      /\/\/# sourceMappingURL=/,
      `${filename} should not include a sourceMappingURL comment by default`,
    );
    assert.equal(
      await fileExists(mapPath),
      false,
      `${filename}.map should not exist by default`,
    );
    if (filename.startsWith("Helper.")) {
      assert.match(
        js,
        /value\.label == null/,
        `${filename} should merge the null and undefined checks`,
      );
    }
    output.set(filename, js);
  }

  return output;
}

/** @param {Map<string, string>} defaultOutput */
async function assertDisabledOutput(defaultOutput) {
  await fs.writeFile(configPath, configWithSourceMap(false));
  await execBuildOrThrow();

  for (const filename of outputFilenames) {
    const jsPath = path.join(import.meta.dirname, "src", filename);
    const mapPath = `${jsPath}.map`;

    const js = await fs.readFile(jsPath, "utf8");
    assert.doesNotMatch(
      js,
      /\/\/# sourceMappingURL=/,
      `${filename} should not include a sourceMappingURL comment when source maps are disabled`,
    );
    assert.equal(
      await fileExists(mapPath),
      false,
      `${filename}.map should be removed when source maps are disabled`,
    );
    assert.equal(
      js,
      defaultOutput.get(filename),
      `${filename} should be unchanged when source maps are disabled`,
    );
  }
}

/** @param {Map<string, string>} defaultOutput */
async function assertInlineOutput(defaultOutput) {
  await fs.writeFile(
    configPath,
    configWithSourceMap({ mode: "inline", sourcesContent: false }),
  );
  await execBuildOrThrow();

  for (const filename of outputFilenames) {
    const jsPath = path.join(import.meta.dirname, "src", filename);
    const mapPath = `${jsPath}.map`;

    const js = await fs.readFile(jsPath, "utf8");
    assert.match(
      js,
      /\/\/# sourceMappingURL=data:application\/json;base64,/,
      `${filename} should include an inline source map`,
    );
    assert.equal(
      stripSourceMappingUrl(js),
      defaultOutput.get(filename),
      `${filename} JS output in inline mode should be byte-identical to source maps disabled`,
    );
    assert.equal(
      await fileExists(mapPath),
      false,
      `${filename}.map should not exist in inline mode`,
    );
    assertSourceMap(filename, js, mapFromInlineComment(js, filename), {
      expectSourcesContent: false,
    });
  }
}

await execClean();
try {
  const defaultOutput = await assertDefaultOutput();
  await assertLinkedOutput(defaultOutput);
  await assertDisabledOutput(defaultOutput);
  await assertHiddenOutput(defaultOutput);
  await assertInlineOutput(defaultOutput);
} finally {
  await fs.writeFile(configPath, originalConfig);
  await execClean();
}
