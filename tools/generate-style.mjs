#!/usr/bin/env node
// Generates the package's copies of Specimen's stylesheet from the one
// file a person edits, public/style.css:
//
//   src/Specimen/Style.purs   the module Specimen.Style, whose `stylesheet`
//                             is the file's text byte for byte, held in a
//                             PureScript raw string ("""...""")
//   cli/assets/style.css      the book generator's copy, the same bytes
//                             (the book's own rules live in book.css)
//
// Usage, from the repository root or anywhere:
//
//   node tools/generate-style.mjs           write both
//   node tools/generate-style.mjs --check   write nothing; exit 1 if either
//                                           differs from what would be written
//
// It refuses to write a stylesheet that a raw string cannot carry exactly:
// one containing """ (which would end the literal), one ending in a double
// quote (which would run into the closing delimiter), a carriage return, a
// byte-order mark, or bytes that are not valid UTF-8. A raw string keeps
// everything else as written, backslashes and the first and last newline
// included, so the compiled value equals the file.
//
// No dependencies beyond Node itself.

import { readFileSync, writeFileSync, existsSync } from "node:fs";
import { dirname, join, relative } from "node:path";
import { fileURLToPath } from "node:url";

const root = join(dirname(fileURLToPath(import.meta.url)), "..");
const sourcePath = join(root, "public", "style.css");
const modulePath = join(root, "src", "Specimen", "Style.purs");
const bookCopyPath = join(root, "cli", "assets", "style.css");

const checkOnly = process.argv.slice(2).includes("--check");
const unknown = process.argv.slice(2).filter((a) => a !== "--check");
if (unknown.length > 0) {
  console.error(`generate-style: unknown argument(s): ${unknown.join(" ")}`);
  process.exit(2);
}

const bytes = readFileSync(sourcePath);
const css = bytes.toString("utf8");

const problems = [];
if (!Buffer.from(css, "utf8").equals(bytes)) problems.push("it is not valid UTF-8");
if (css.startsWith("﻿")) problems.push("it begins with a byte-order mark");
if (css.includes('"""')) problems.push('it contains """, which would end the raw string');
if (css.endsWith('"')) problems.push("it ends in a double quote, which would run into the closing \"\"\"");
if (css.includes("\r")) problems.push("it contains a carriage return");
if (problems.length > 0) {
  console.error(`generate-style: refusing to generate from ${relative(root, sourcePath)}:`);
  for (const p of problems) console.error(`  - ${p}`);
  process.exit(1);
}

const moduleText = `-- | GENERATED FILE. Never edit it by hand.
-- |
-- | Generated from \`public/style.css\` by \`node tools/generate-style.mjs\`
-- | (also \`npm run style\`). Edit the stylesheet, then run that command;
-- | \`node tools/generate-style.mjs --check\` fails while this module is out
-- | of step with the file.
-- |
-- | Specimen's stylesheet: the rules for the markup \`Specimen.Render\`
-- | emits. It names the fonts Inter and JetBrains Mono and does not load
-- | them; loading them is the page's job, and without them it falls back to
-- | system faces.
module Specimen.Style
  ( stylesheet
  , styleElement
  ) where

import Halogen.HTML as HH

-- | The text of \`public/style.css\`, byte for byte. Write it to a file
-- | beside a static build, or inline it in a page you assemble as a string.
stylesheet :: String
stylesheet = """${css}"""

-- | A \`<style>\` element holding \`stylesheet\`, for a Halogen page that is
-- | rendered in the browser. Not for string rendering: an HTML string
-- | renderer escapes text, which turns the \`>\` of a child selector into
-- | \`&gt;\`; a static page should take \`stylesheet\` itself.
styleElement :: forall w i. HH.HTML w i
styleElement = HH.style_ [ HH.text stylesheet ]
`;

const outputs = [
  { path: modulePath, text: moduleText },
  { path: bookCopyPath, text: css },
];

if (checkOnly) {
  const stale = outputs.filter(
    ({ path, text }) => !existsSync(path) || readFileSync(path, "utf8") !== text
  );
  if (stale.length > 0) {
    for (const { path } of stale) {
      console.error(`generate-style: ${relative(root, path)} is not what public/style.css generates`);
    }
    console.error("generate-style: run `node tools/generate-style.mjs` and commit the result");
    process.exit(1);
  }
  console.log("generate-style: src/Specimen/Style.purs and cli/assets/style.css match public/style.css");
} else {
  for (const { path, text } of outputs) {
    if (existsSync(path) && readFileSync(path, "utf8") === text) continue;
    writeFileSync(path, text);
    console.log(`generate-style: wrote ${relative(root, path)}`);
  }
}
