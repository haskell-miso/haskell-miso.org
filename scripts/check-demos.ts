// Verifies that every demo's displayed source (the `<name>Source` multiline
// string) is exactly the code that runs (between `-- >>> <name>` and
// `-- <<< <name>` markers) in shared/Site/Demos.hs, and the same for the
// sources the landing page (shared/Site/Home.hs) opens its sections to.
//
// The running code may branch on `__MHS__` for the MicroHs build; the
// displayed source is the GHC branch, so `__MHS__` is taken as undefined.
//
//   bun scripts/check-demos.ts
import { readFileSync } from "fs";

const files = ["../shared/Site/Demos.hs", "../shared/Site/Home.hs"];
let file = "";
let lines: string[] = [];

function region(name: string): string {
  const start = lines.indexOf(`-- >>> ${name}`);
  const end = lines.indexOf(`-- <<< ${name}`);
  if (start < 0 || end < 0) throw new Error(`markers for ${name} not found`);
  return ghcBranch(name, lines.slice(start + 1, end)).join("\n").trimEnd();
}

// Keep the lines GHC compiles: drop `#ifdef __MHS__` blocks, keep their
// `#else` and any `#ifndef __MHS__` block. Any other CPP is an error, since
// the displayed source could not be compared against it.
function ghcBranch(name: string, src: string[]): string[] {
  const keep: boolean[] = []; // one entry per open #if: is this branch compiled?
  const out: string[] = [];
  for (const line of src) {
    const d = line.trim();
    if (d === "#ifdef __MHS__") keep.push(false);
    else if (d === "#ifndef __MHS__") keep.push(true);
    else if (d === "#else" && keep.length) keep.push(!keep.pop()!);
    else if (d === "#endif" && keep.length) keep.pop();
    else if (d.startsWith("#")) throw new Error(`${name}: unsupported CPP line: ${d}`);
    else if (keep.every((k) => k)) out.push(line);
  }
  if (keep.length) throw new Error(`${name}: unterminated #ifdef`);
  return out;
}

// Re-implement GHC MultilineStrings: strip common indentation, drop the
// leading newline and trailing whitespace-only line, then unescape.
function multiline(name: string): string {
  const header = lines.findIndex((l) => l.startsWith(`${name}Source = """`));
  if (header < 0) throw new Error(`${name}Source not found`);
  let i = header + 1;
  const body: string[] = [];
  while (!lines[i].trim().startsWith('"""')) body.push(lines[i++]);
  const nonBlank = body.filter((l) => l.trim().length > 0);
  const indent = Math.min(...nonBlank.map((l) => l.match(/^ */)![0].length));
  return body
    .map((l) => (l.trim().length ? l.slice(indent) : ""))
    .join("\n")
    .replace(/\\"/g, '"')
    .replace(/\\\\/g, "\\")
    .trimEnd();
}

let ok = true;
for (const path of files) {
file = readFileSync(new URL(path, import.meta.url), "utf8");
lines = file.split("\n");
const names = [...file.matchAll(/^-- >>> (\w+)$/gm)].map((m) => m[1]);
for (const name of names) {
  const a = region(name);
  const b = multiline(name);
  if (a !== b) {
    ok = false;
    console.error(`✗ ${name}: displayed source differs from executing code`);
    const al = a.split("\n"), bl = b.split("\n");
    for (let i = 0; i < Math.max(al.length, bl.length); i++) {
      if (al[i] !== bl[i]) { console.error(`  code   ${i + 1}: ${al[i]}\n  source ${i + 1}: ${bl[i]}`); break; }
    }
  } else {
    console.log(`✓ ${name}`);
  }
}
}
process.exit(ok ? 0 : 1);
