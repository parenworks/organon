// organon.mjs - call the organon executable from Node.
//
//   import { parseOrg, emitOrg, normalizeOrg } from "./organon.mjs";
//
// Set ORGANON_BIN to the executable built by `make build`
// (defaults to `organon` on PATH).

import { execFile } from "node:child_process";

const BIN = process.env.ORGANON_BIN || "organon";

function run(command, input) {
  return new Promise((resolve, reject) => {
    const child = execFile(
      BIN,
      [command],
      { encoding: "utf8", maxBuffer: 256 * 1024 * 1024 },
      (error, stdout, stderr) => {
        if (error) reject(new Error(stderr.trim() || error.message));
        else resolve(stdout);
      }
    );
    child.stdin.end(input, "utf8");
  });
}

/** Parse org text into a JSON AST ({ type: "document", children: [...] }). */
export async function parseOrg(text) {
  return JSON.parse(await run("parse", text));
}

/** Emit org text from a JSON AST: a document or a single node. */
export function emitOrg(ast) {
  return run("emit", JSON.stringify(ast));
}

/** Parse and re-emit org text, giving organon's canonical layout. */
export function normalizeOrg(text) {
  return run("normalize", text);
}
