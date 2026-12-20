#!/usr/bin/env node
// SAP_BASIS 700 (SP12) compatibility gate.
//
// abaplint with syntax.version v700 does NOT catch everything that breaks the import on
// a 7.00 system (see AGENTS.md, "Old-release compatibility"). This script fails on the
// constructs that have actually broken ECC imports. It runs as part of `npm run lint`.
//
// Usage: node scripts/check-abap700.mjs [files...]   (default: src/**/*.abap + *.prog.abap)
//
// A real false positive can be waived on its line with the comment  " abap700-ok: <reason>
// Never waive a finding just to make the check pass: the 7.00 import will still fail.

import { readFileSync, readdirSync, statSync } from 'node:fs';
import { join, relative, basename } from 'node:path';

const root = process.cwd();

function walk(dir, out) {
  for (const name of readdirSync(dir)) {
    const p = join(dir, name);
    if (statSync(p).isDirectory()) walk(p, out);
    else if (name.endsWith('.abap')) out.push(p);
  }
  return out;
}

let files = process.argv.slice(2);
if (files.length === 0) {
  files = walk(join(root, 'src'), []);
  for (const name of readdirSync(root)) if (name.endsWith('.prog.abap')) files.push(join(root, name));
}

// Removes comments and blanks string literals (keeping their quotes and length) so the
// rules only see code. Returns the cleaned lines.
function codeLines(text) {
  return text.split(/\r?\n/).map((line) => {
    if (line.startsWith('*')) return '';
    let out = '';
    let quote = null;
    for (let i = 0; i < line.length; i++) {
      const ch = line[i];
      if (quote) {
        if (ch === quote) {
          if (line[i + 1] === quote) { out += '  '; i++; continue; }
          quote = null;
          out += ch;
        } else out += ' ';
        continue;
      }
      if (ch === '"') break;
      if (ch === "'" || ch === '`' || ch === '|') { quote = ch; out += ch; continue; }
      out += ch;
    }
    return out;
  });
}

// Built-in functions that do not exist on 7.00 (7.02+). lines/strlen/xstrlen are fine.
const NEW_FUNCTIONS = [
  'replace', 'condense', 'to_upper', 'to_lower', 'to_mixed', 'from_mixed', 'substring',
  'substring_after', 'substring_before', 'substring_from', 'substring_to', 'shift_left',
  'shift_right', 'boolc', 'boolx', 'xsdbool', 'concat_lines_of', 'escape', 'matches',
  'contains', 'contains_any_of', 'contains_any_not_of', 'line_exists', 'line_index',
  'cmax', 'cmin', 'nmax', 'nmin', 'repeat', 'reverse', 'segment', 'char_off', 'distance',
  'find_end', 'find_any_of', 'find_any_not_of', 'count_any_of', 'count_any_not_of',
];

// Classes/types missing on 7.00 that must never be referenced statically.
const MISSING_STATIC = [
  'cl_abap_unit_assert', 'cl_abap_codepage', 'cl_system_uuid', '/ui2/cl_json', 'cl_abap_pse',
  'cl_abap_testdouble', 'cl_osql_test_environment', 'cl_cds_test_environment',
];
const MISSING_TYPES = [
  'symsg', 'symsg_tab', 'syst_batch', 'syst_subrc', 'syst_msgid', 'syst_msgno', 'syst_msgty',
  'syst_msgv', 'stms_flag', 'stms_tp_import', 'stms_tp_imports', 'stms_tp_forwards',
  'stms_tp_maintains', 'stms_tr_requests', 'wbobjtype', 'cls_attribute', 'cls_attribute_name',
  'cls_linked_objects', 'pak_object_key', 'seop_methods_w_include', 'sysuuid_c32', 'decfloat34',
  'decfloat16', 'int8', 'abap_boolean',
];

// Function modules and authorization objects missing on 7.00. Naming them in the statement
// publishes them as required SAP entries, so the install aborts even when the code has a fallback.
const MISSING_LITERALS = ['tr_req_check_key_str', 'sbuf_reset_buffered_table', 's_tabu_nam'];

const ABAP_TYPES = /\babap_(true|false|bool|undefined|parmbind|parmbind_tab|excpbind|excpbind_tab|func_\w+|typekind_\w+|component_tab)\b/i;

// Splits cleaned lines into statements, remembering the first line of each.
function statements(lines) {
  const out = [];
  let cur = '';
  let start = 0;
  lines.forEach((line, idx) => {
    let rest = line;
    while (rest.length) {
      // a '.' that ends a statement: not inside a literal (literals are blanked), followed by space/EOL
      const m = /\.(\s|$)/.exec(rest);
      if (!m) { if (!cur.trim()) start = idx; cur += ' ' + rest; break; }
      if (!cur.trim()) start = idx;
      cur += ' ' + rest.slice(0, m.index);
      out.push({ text: cur.replace(/\s+/g, ' ').trim(), line: start });
      cur = '';
      rest = rest.slice(m.index + 1);
    }
  });
  if (cur.trim()) out.push({ text: cur.replace(/\s+/g, ' ').trim(), line: start });
  // chained statements (DATA: a, b.) are fine to treat as one
  return out;
}

const findings = [];
function report(file, line, rule, msg) {
  findings.push({ file: relative(root, file), line: line + 1, rule, msg });
}

// A "call paren" is '(' directly after an identifier and followed by blank or ')':
// meth( ... ), cl=>meth( ), lines( x ). lv_x(10) / lv_x+5(3) are offset/length, not calls.
function nestedCallCheck(stmt) {
  const t = stmt.text;
  if (/^(METHODS|CLASS-METHODS|DATA|TYPES|CONSTANTS|STATICS|CLASS-DATA|FIELD-SYMBOLS|SELECT|WHERE|PERFORM|FORM)\b/i.test(t)) return null;
  const stack = [];
  const re = /([\w\/~>=-]*[\w\/])\(\s|\(|\)/g;
  let m;
  while ((m = re.exec(t)) !== null) {
    if (m[0] === ')') { stack.pop(); continue; }
    if (m[1] && m[0].endsWith('( ') || (m[1] && /\(\s$/.test(m[0]))) {
      const name = m[1];
      if (stack.includes('call')) return name;
      stack.push('call');
    } else stack.push('paren');
  }
  return null;
}

for (const file of files) {
  const raw = readFileSync(file, 'utf8');
  const rawLines = raw.split(/\r?\n/);
  const lines = codeLines(raw);
  const waived = (i) => /"\s*abap700-ok\b/i.test(rawLines[i] || '');

  lines.forEach((l, i) => {
    if (waived(i)) return;
    const lc = l.toLowerCase();
    if (/&&/.test(l)) report(file, i, 'concat-operator', "'&&' does not exist on 7.00: use CONCATENATE ... INTO");
    if (/##\w/.test(l)) report(file, i, 'pragma', "pragmas (##...) break the 7.00 import: use a pseudo-comment (\"#EC ...) or nothing");
    if (/\bORDER\s+BY\s+PRIMARY\s+KEY\b/i.test(l)) report(file, i, 'order-by-primary-key', 'ORDER BY PRIMARY KEY fails on views on 7.00: name the fields or use SELECT SINGLE');
    if (/\b(RISK\s+LEVEL|DURATION\s+(SHORT|MEDIUM|LONG))\b/i.test(l))
      report(file, i, 'test-class-additions', 'RISK LEVEL / DURATION additions do not exist on 7.00: use the "#AU Risk_Level / "#AU Duration pseudo-comments');
    for (const name of MISSING_STATIC) {
      const re = new RegExp('(^|[^\\w/\'])' + name.replace(/\//g, '\\/') + '\\b', 'i');
      if (re.test(l)) report(file, i, 'missing-class', `${name.toUpperCase()} does not exist on 7.00: see AGENTS.md for the replacement or resolve it dynamically`);
    }
    // the literal is blanked in the cleaned line: read it from the raw one
    const lit = /\b(?:CALL\s+FUNCTION|AUTHORITY-CHECK\s+OBJECT)\s+'/i.test(l)
      && /\b(?:CALL\s+FUNCTION|AUTHORITY-CHECK\s+OBJECT)\s+'([^']+)'/i.exec(rawLines[i]);
    if (lit && MISSING_LITERALS.includes(lit[1].toLowerCase()))
      report(file, i, 'required-entry', `${lit[1]} does not exist on 7.00 and a literal makes it a required SAP entry: pass the name through a variable`);
    const tm = /\b(TYPE|LIKE)\s+(REF\s+TO\s+|STANDARD\s+TABLE\s+OF\s+|TABLE\s+OF\s+|SORTED\s+TABLE\s+OF\s+|HASHED\s+TABLE\s+OF\s+)?([\w\/]+)/gi;
    let mm;
    while ((mm = tm.exec(l)) !== null) {
      const ty = mm[3].toLowerCase();
      if (MISSING_TYPES.includes(ty) || /^syst_msgv\d$/.test(ty) || /^stms_/.test(ty))
        report(file, i, 'missing-type', `type ${ty.toUpperCase()} does not exist on 7.00: use the sy-field / project-owned type / dynamic CREATE DATA`);
    }
    for (const fn of NEW_FUNCTIONS) {
      const re = new RegExp('(^|[^\\w>~\\-/])' + fn + '\\(\\s', 'i');
      if (re.test(l)) report(file, i, 'builtin-702', `built-in function ${fn}( ) does not exist on 7.00: use the classic statement (REPLACE, CONDENSE, TRANSLATE, READ TABLE ... TRANSPORTING NO FIELDS, ...)`);
    }
    if (/\s\)\s*(->|=>)\s*\w/.test(l)) report(file, i, 'method-chaining', 'method chaining does not exist on 7.00: call into a variable first');
    if (/^\s*(APPEND|INSERT)\s+[\w\/]+((=>|->)[\w~\/]+)?\(\s/i.test(l)) report(file, i, 'call-in-append', 'APPEND/INSERT of a method call fails on 7.00: assign it to a variable first');
    if (/\bINDEX\s+[\w\-]+\s+[-+*\/]\s+[\w(]/i.test(l)) report(file, i, 'calc-operand', 'calculation as INDEX operand fails on 7.00: compute into a variable first');
    if (/^\s*(CASE|WHEN|CHECK|WHILE|IF|ELSEIF)\b.*\s(DIV|MOD|\*\*)\s/i.test(l)) report(file, i, 'calc-operand', 'calculation expression as operand of a control statement fails on 7.00: compute into a variable first');
    if (/^\s*CASE\s+\S+\s*[-+*\/]\s/i.test(l)) report(file, i, 'calc-operand', 'calculation expression as CASE operand fails on 7.00: compute into a variable first');
    if (/(=|\bIF|\bAND|\bOR|\bNOT)\s+[\w\/]+((=>|->)[\w~\/]+)?\(\s*(EXPORTING|IMPORTING|CHANGING|RECEIVING|EXCEPTIONS)\b/i.test(l))
      report(file, i, 'functional-call-keywords', 'section keywords inside a functional call fail on 7.00: drop EXPORTING, or use CALL METHOD');
  });

  for (const st of statements(lines)) {
    if (waived(st.line)) continue;
    const t = st.text;
    if (/^(CLASS-)?METHODS\b/i.test(t) && /\bRETURNING\b/i.test(t) && /\b(EXPORTING|CHANGING)\b/i.test(t))
      report(file, st.line, 'returning-with-exporting', 'RETURNING together with EXPORTING/CHANGING is not allowed on 7.00: make the result EXPORTING and use CALL METHOD');
    const inner = nestedCallCheck(st);
    if (inner) report(file, st.line, 'call-as-parameter', `method/function call ${inner}( ) used inside another call fails on 7.00: call it into a variable first`);
  }
}

// TYPE-POOLS abap must be declared explicitly on 7.00.
const groups = new Map();
for (const file of files) {
  const b = basename(file);
  let key = null, main = false;
  let m;
  if ((m = /^(.*)\.clas\.(abap|locals_imp\.abap|locals_def\.abap|testclasses\.abap|macros\.abap)$/.exec(b))) { key = 'clas:' + m[1]; main = m[2] === 'abap'; }
  else if ((m = /^(.*)\.fugr\.(.*)\.abap$/.exec(b))) { key = 'fugr:' + m[1]; main = /top$/.test(m[2]); }
  else if ((m = /^(.*)\.(prog|intf)\.abap$/.exec(b))) { key = m[2] + ':' + m[1]; main = true; }
  if (!key) continue;
  const g = groups.get(key) || { main: null, uses: null };
  const code = codeLines(readFileSync(file, 'utf8'));
  if (main) g.main = { file, code };
  if (!g.uses) {
    const idx = code.findIndex((l) => ABAP_TYPES.test(l));
    if (idx >= 0) g.uses = { file, line: idx };
  }
  groups.set(key, g);
}
for (const [key, g] of groups) {
  if (!g.uses || !g.main) continue;
  if (!g.main.code.some((l) => /\bTYPE-POOLS?\s*:?\s*(\w+\s*,\s*)*abap\b/i.test(l)))
    report(g.uses.file, g.uses.line, 'type-pools', `uses the abap type group but ${relative(root, g.main.file)} has no TYPE-POOLS abap (needed on 7.00)`);
}

if (findings.length) {
  for (const f of findings) console.log(`${f.file}:${f.line}  [${f.rule}]  ${f.msg}`);
  console.log(`\nabap700: ${findings.length} issue(s). Fix them (see AGENTS.md "Old-release compatibility"); do not waive to pass.`);
  process.exit(1);
}
console.log(`abap700: 0 issue(s) found, ${files.length} file(s) checked`);
