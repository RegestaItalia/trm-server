#!/usr/bin/env node
// Guard for the ABAP pretty-print workflow (.github/workflows/abap-pretty-print.yml).
//
// Proves that the formatter changed only layout: whitespace, line breaks and the
// upper/lower case of keywords and identifiers. For every ABAP file that differs from
// git HEAD, both versions are split into tokens and compared:
//   - code tokens (split on whitespace; trailing "." "," ":" split off) compare
//     case-insensitively;
//   - text literals ('...', `...`, |...|) must be identical, and so must whether code
//     touches them without a blank (IN ('A') is not IN ( 'A' ) on 7.00), except a
//     blank after an operator (x ='A' -> x = 'A');
//   - comments must be identical apart from whitespace, and pseudo comments ("#EC,
//     ABAP Doc "!) must keep their exact prefix. A closing ")" "." "," may move up in
//     front of a line-end comment; nothing else may cross a comment.
// Exits 1 and lists the first difference per file if anything else changed.
//
// Usage: node scripts/check-format-only.mjs [files...]   (default: changed *.abap vs HEAD)

import { readFileSync } from 'node:fs';
import { execFileSync } from 'node:child_process';

function git(args) {
  return execFileSync('git', args, { encoding: 'utf8', maxBuffer: 256 * 1024 * 1024 });
}

let files = process.argv.slice(2);
if (files.length === 0) {
  files = git(['diff', '--name-only', 'HEAD', '--', '*.abap']).split('\n').filter(Boolean);
}

function pushCode(tokens, chunk) {
  if (chunk === '') return;
  const tail = [];
  while (chunk.length > 1 && /[.,:]$/.test(chunk)) {
    tail.unshift(chunk.slice(-1));
    chunk = chunk.slice(0, -1);
  }
  tokens.push('C' + chunk.toUpperCase());
  for (const t of tail) tokens.push('C' + t);
}

function normComment(text, kind) {
  const t = text.replace(/\s+$/, '');
  if (t.startsWith('"#') || t.startsWith('"!')) return kind + t.slice(0, 2) + t.slice(2).replace(/\s+/g, '');
  return kind + t.replace(/\s+/g, '');
}

function tokenize(text) {
  const tokens = [];
  for (const line of text.split(/\r?\n/)) {
    const lineStart = tokens.length;
    if (line.startsWith('*')) {
      tokens.push(normComment(line, 'K'));
      continue;
    }
    let chunk = '';
    let i = 0;
    while (i < line.length) {
      const ch = line[i];
      if (ch === '"') {
        pushCode(tokens, chunk);
        chunk = '';
        // "E": comment behind code on the same line; "K": comment-only line
        tokens.push(normComment(line.slice(i), tokens.length > lineStart ? 'E' : 'K'));
        break;
      }
      if (ch === "'" || ch === '`' || ch === '|') {
        // literal: runs to the matching quote (a doubled quote is an escaped quote)
        let j = i + 1;
        while (j < line.length) {
          if (line[j] === ch) {
            if (line[j + 1] === ch && ch !== '|') { j += 2; continue; }
            break;
          }
          if (ch === '|' && line[j] === '\\') j++;
          j++;
        }
        // "J" marks code glued to the literal without a blank: ('A' differs from ( 'A'.
        // A blank after a pure operator (='A' -> = 'A') is allowed: it never changes meaning.
        if (chunk !== '') {
          pushCode(tokens, chunk);
          if (!/^[=<>+\-*\/&?]+$/.test(chunk)) tokens.push('J');
        }
        chunk = '';
        tokens.push('L' + line.slice(i, j + 1));
        i = j + 1;
        if (i < line.length && !/\s/.test(line[i]) && line[i] !== '"') tokens.push('J');
        continue;
      }
      if (/\s/.test(ch)) {
        pushCode(tokens, chunk);
        chunk = '';
      } else {
        chunk += ch;
      }
      i++;
    }
    pushCode(tokens, chunk);
  }
  // Canonical position for closing punctuation moved up in front of a line-end comment
  // ('x' "#EC NOTEXT / ). -> 'x' ). "#EC NOTEXT): the comment stays on the code's line.
  for (let k = tokens.length - 2; k >= 0; k--) {
    let m = k;
    while (m + 1 < tokens.length && tokens[m].startsWith('E') && /^C[).,]$/.test(tokens[m + 1])) {
      [tokens[m], tokens[m + 1]] = [tokens[m + 1], tokens[m]];
      m++;
    }
  }
  return tokens;
}

let failed = 0;
for (const file of files) {
  let before;
  try {
    before = git(['show', `HEAD:${file}`]);
  } catch {
    continue; // new file: nothing to compare against
  }
  const after = readFileSync(file, 'utf8');
  const a = tokenize(before);
  const b = tokenize(after);
  const n = Math.max(a.length, b.length);
  for (let k = 0; k < n; k++) {
    if (a[k] !== b[k]) {
      failed++;
      console.log(`${file}: token ${k} changed: ${JSON.stringify(a[k])} -> ${JSON.stringify(b[k])}`);
      break;
    }
  }
}

if (failed > 0) {
  console.log(`\n${failed} file(s) changed beyond whitespace/case. Not a pure pretty print.`);
  process.exit(1);
}
console.log(`check-format-only: ${files.length} file(s) checked, only whitespace/case changed.`);
