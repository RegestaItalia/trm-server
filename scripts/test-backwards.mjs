#!/usr/bin/env node
// Backwards-compatibility check against a real old-release SAP system, over RFC.
//
// `npm run lint` proves the code parses as 7.00 ABAP. It cannot prove that the standard SAP
// objects the code uses exist on an old release, with the same signature. This script does:
//
//   1. extracts every STATIC reference to a standard object from src/ (+ the root installer):
//      function modules and the parameters passed, classes/interfaces and the components and
//      method parameters used, DDIC types/tables/views and the fields used, data elements,
//      domains, table types, search helps, type-pool members, database tables and the SQL
//      fields read/written, programs (SUBMIT/PERFORM IN PROGRAM/INCLUDE), transactions,
//      message numbers, authorization objects/fields, transformations. Dynamic references
//      (CALL METHOD ('X')=>('Y'), CALL FUNCTION lv_name, SELECT FROM (lv_tab), CREATE DATA
//      TYPE ('X') ...) are skipped by design: they exist precisely because the target may not
//      have the object, and the code degrades at runtime.
//      Own objects (/ATRM/*, Z*, Y*) and local definitions are skipped.
//   2. reads every referenced object on the REFERENCE system (env SAP_*) and on the
//      BACKWARDS system (env BACKWARDS_CHECK_SAP_*), via RFC_READ_TABLE, DDIF_FIELDINFO_GET
//      and RPY_PROGRAM_READ, and compares them, as far as the code's usage is concerned.
//
// Result per finding:
//   OK          present on the backwards system and compatible with how the code uses it
//   MISSING     absent on the backwards system (object, component, parameter, field ...)
//   DIFFERENT   present, but different in a way that can matter (type, remote flag, ...)
//   ACK         a MISSING/DIFFERENT finding acknowledged in scripts/test-backwards.ack.json
//   UNRESOLVED  not found on the REFERENCE system either: an extraction false positive or
//               an object that does not exist anywhere (never fails the run)
//
// Acknowledging a finding: add {"id": "<finding id>", "reason": "<why it is fine>"} to
// scripts/test-backwards.ack.json. "id" is the id printed in brackets, '*' is a wildcard.
// Optional "status" pins the ack to MISSING or DIFFERENT. An ack that no longer matches
// anything is reported as stale. `--ack-template` prints entries for every open finding.
//
// Usage: npm run test-backwards [-- --verbose] [--only=FUNC,CLAS] [--json=report.json]
//                                [--ack=file] [--ack-template] [--extract-only] [--src-root=dir]
//
// Connection (env or .env): <PREFIX>ASHOST, <PREFIX>INSTANCE (or SYSNR, default 00),
// <PREFIX>CLIENT, <PREFIX>USER, <PREFIX>PASSWORD, <PREFIX>LANGUAGE, optional <PREFIX>SAPROUTER,
// with PREFIX = SAP_ (reference) and BACKWARDS_CHECK_SAP_ (backwards system).
// Needs node-rfc + the SAP NW RFC SDK (local node_modules or a global npm install).
// Exit code 1 when an open (not acknowledged) MISSING or DIFFERENT finding remains.

import { readFileSync, readdirSync, statSync, existsSync, writeFileSync } from 'node:fs';
import { join, relative, dirname } from 'node:path';
import { createRequire } from 'node:module';
import { execSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';
import abaplint from '@abaplint/core';

const { Registry, MemoryFile } = abaplint;
const root = join(dirname(fileURLToPath(import.meta.url)), '..');

// ---------------------------------------------------------------- arguments
const args = process.argv.slice(2);
const flag = (n) => args.includes(`--${n}`);
const opt = (n) => { const a = args.find((x) => x.startsWith(`--${n}=`)); return a ? a.slice(n.length + 3) : undefined; };
const VERBOSE = flag('verbose');
const ONLY = opt('only') ? opt('only').toUpperCase().split(',') : null;
const ACK_FILE = opt('ack') || join(root, 'scripts', 'test-backwards.ack.json');
const SRC_ROOT = opt('src-root') || root; // another checkout to scan (its src/ and *.prog.abap); .env stays this repo's

// ---------------------------------------------------------------- reference model
// kind -> NAME -> { kind, name, where:Set, comps: Map(COMP -> {where:Set, calls:[]}), calls:[] }
const KINDS = ['FUNC', 'CLAS', 'TYPE', 'DBTAB', 'TYPG', 'DOMA', 'SHLP', 'PROG', 'TRAN', 'MSAG', 'AUTH', 'AUTHFLD', 'XSLT'];
const refs = Object.fromEntries(KINDS.map((k) => [k, new Map()]));

const isOwn = (n) => /^(\/ATRM\/|Z|Y)/i.test(n);
const BUILTIN = new Set(('C N D T I F P X STRING XSTRING DECFLOAT16 DECFLOAT34 INT8 INT1 INT2 B S UTCLONG ANY DATA ' +
  'SIMPLE CSEQUENCE CLIKE XSEQUENCE NUMERIC OBJECT TABLE INDEX HASHED SORTED STANDARD').split(' '));

function ref(kind, name, where) {
  name = name.toUpperCase();
  let r = refs[kind].get(name);
  if (!r) { r = { kind, name, where: new Set(), comps: new Map(), calls: [] }; refs[kind].set(name, r); }
  if (where) r.where.add(where);
  return r;
}
function comp(r, c, where, extra) {
  c = c.toUpperCase();
  let e = r.comps.get(c);
  if (!e) { e = { where: new Set(), calls: [] }; r.comps.set(c, e); }
  if (where) e.where.add(where);
  if (extra) Object.assign(e, extra);
  return e;
}

// ---------------------------------------------------------------- source files
function walk(dir, out) {
  for (const n of readdirSync(dir)) {
    const p = join(dir, n);
    if (statSync(p).isDirectory()) walk(p, out); else out.push(p);
  }
  return out;
}
const files = (existsSync(join(SRC_ROOT, 'src')) ? walk(join(SRC_ROOT, 'src'), []) : []).filter((f) => /\.(abap|xml)$/.test(f));
for (const n of readdirSync(SRC_ROOT)) if (n.endsWith('.prog.abap')) files.push(join(SRC_ROOT, n));

const reg = new Registry();
for (const f of files) reg.addFile(new MemoryFile(relative(SRC_ROOT, f).replace(/^.*\//, ''), readFileSync(f, 'utf8')));
reg.parse();
const relOf = new Map(files.map((f) => [relative(SRC_ROOT, f).replace(/^.*\//, ''), relative(SRC_ROOT, f)]));

const abapFiles = [];
for (const o of reg.getObjects()) for (const f of o.getABAPFiles?.() ?? []) abapFiles.push(f);

function exprs(node, name, out = []) {
  for (const c of node.getChildren?.() ?? []) {
    if (c.constructor.name === 'ExpressionNode') { if (c.get().constructor.name === name) out.push(c); exprs(c, name, out); }
  }
  return out;
}
// TYPE-POOLS: abap, icon.  (the keyword itself is lexed as TYPE - POOLS)
const poolNames = (toks) => toks.map((t) => t.getStr().toUpperCase()).filter((s) => /^\w+$/.test(s) && s !== 'TYPE' && s !== 'POOLS' && s !== 'TYPE-POOLS');

// ---------------------------------------------------------------- pass 1: local definitions
const locals = new Set(['ME', 'SUPER']);
const pools = new Set();
const DEF_STATEMENTS = new Set(['ClassDefinition', 'ClassImplementation', 'ClassDeferred', 'ClassDefinitionLoad',
  'Interface', 'InterfaceDeferred', 'InterfaceLoad']);
for (const f of abapFiles) {
  for (const st of f.getStatements()) {
    const sn = st.get().constructor.name;
    const toks = st.getTokens();
    if (DEF_STATEMENTS.has(sn) && toks[1]) locals.add(toks[1].getStr().toUpperCase());
    if (/^(Type|TypeBegin|TypeEnum|TypeEnumBegin|TypeMesh|TypeMeshBegin)$/.test(sn)) {
      const d = exprs(st, 'NamespaceSimpleName')[0] ?? exprs(st, 'DefinitionName')[0];
      if (d) locals.add(d.concatTokens().toUpperCase());
    }
    if (sn === 'TypePools') for (const p of poolNames(toks)) pools.add(p);
  }
}
const skipName = (n) => !n || isOwn(n) || locals.has(n.toUpperCase()) || /[()'`|]/.test(n);

// ---------------------------------------------------------------- pass 2: references in ABAP
const SECTION = { EXPORTING: 'I', IMPORTING: 'E', TABLES: 'T', CHANGING: 'C', EXCEPTIONS: 'X', RECEIVING: 'R' };
const NOT_PARAMS = new Set(['OTHERS', 'ERROR_MESSAGE']);
// keywords lexed as NAME - NAME, never a component access
const DASH_KEYWORDS = new Set(['EXCEPTION-TABLE', 'PARAMETER-TABLE', 'TYPE-POOLS', 'TYPE-POOL', 'MESSAGE-ID', 'LINE-SIZE',
  'LINE-COUNT', 'NO-GAP', 'NO-SIGN', 'NO-ZERO', 'NO-GROUPING', 'NO-DISPLAY', 'NO-EXTENSION', 'NO-INTERVALS', 'END-OF-SELECTION',
  'START-OF-SELECTION', 'AT-SELECTION', 'TOP-OF-PAGE', 'END-OF-PAGE', 'LEFT-JUSTIFIED', 'RIGHT-JUSTIFIED', 'CLASS-DATA',
  'CLASS-METHODS', 'CLASS-EVENTS', 'FIELD-SYMBOLS', 'READ-ONLY', 'LOAD-OF-PROGRAM', 'IS-SUPPLIED', 'AS-CHECKBOX', 'USER-COMMAND',
  'NON-UNIQUE', 'LINE-SELECTION', 'CASE-SENSITIVE']);
const adjacent = (a, b) => a && b && a.getRow() === b.getRow() && a.getEnd().getCol() === b.getStart().getCol();
const strip = (s) => s.replace(/^'|'$/g, '');
const isLiteral = (s) => /^'.*'$/.test(s);

// Parameter names passed in a parameter list: tokens[from..to), sections switch on keywords,
// names are the tokens followed by '=' at the list's own nesting level.
function scanParams(toks, from, to, defaultSection) {
  const params = []; let section = defaultSection; let depth = 0; let positional = false; let any = false;
  for (let i = from; i < to; i++) {
    const s = toks[i].getStr();
    if (s === '(' || s.endsWith('(')) { depth++; continue; }
    if (s === ')' || s.startsWith(')')) { depth--; continue; }
    if (depth !== 0) continue;
    const up = s.toUpperCase();
    if (SECTION[up]) { section = SECTION[up]; continue; }
    if (up === 'PARAMETER-TABLE' || up === 'EXCEPTION-TABLE') return { params, dynamic: true };
    any = true;
    if (toks[i + 1]?.getStr() === '=' && /^[\w/~]+$/.test(s) && !(section === 'X' && NOT_PARAMS.has(up))) params.push({ name: up, section });
  }
  if (any && params.length === 0) positional = true;
  return { params, positional };
}
function matchParen(toks, i) { // toks[i] is '(' -> index of the matching ')'
  let d = 0;
  for (let j = i; j < toks.length; j++) {
    const s = toks[j].getStr();
    if (s === '(' || s.endsWith('(')) d++;
    if (s === ')' || s.startsWith(')')) { d--; if (d === 0) return j; }
  }
  return toks.length;
}
for (const f of abapFiles) {
  const rel = relOf.get(f.getFilename()) ?? f.getFilename();
  // variables of this file: TYPE REF TO <class> (for var->comp) and TYPE [TABLE OF] <ddic> (for var-comp).
  // Scoping is ignored: a name declared with two different types in the file is not resolved.
  const varType = new Map(); const varDdic = new Map();
  const note = (m, v, t) => { if (!m.has(v)) m.set(v, new Set()); m.get(v).add(t); };
  const stmts = f.getStatements();
  for (const st of stmts) {
    const t = st.getTokens(); const u = (i) => t[i]?.getStr().toUpperCase();
    for (let i = 1; i + 1 < t.length; i++) {
      if (u(i) !== 'TYPE') continue;
      let v = u(i - 1); if (v === ')' && i > 1) v = u(i - 2);
      if (u(i + 1) === 'REF' && u(i + 2) === 'TO' && t[i + 3]) { note(varType, v, u(i + 3)); continue; }
      let j = i + 1;
      if (/^(STANDARD|SORTED|HASHED|ANY)$/.test(u(j))) j++;
      if (u(j) === 'TABLE' && u(j + 1) === 'OF') j += 2; else if (u(j) === 'LINE' && u(j + 1) === 'OF') j += 2;
      if (u(j) === 'RANGE' || !t[j] || !/^[\w/]+$/.test(t[j].getStr())) continue;
      if (t[j + 1] && (t[j + 1].getStr() === '-' || t[j + 1].getStr() === '=>') && adjacent(t[j], t[j + 1])) continue; // tab-field: a scalar
      note(varDdic, v, u(j));
    }
  }

  for (const st of stmts) {
    const sn = st.get().constructor.name;
    if (sn === 'Unknown' || sn === 'Comment' || sn === 'Empty' || sn === 'MacroContent') continue;
    const toks = st.getTokens();
    const where = `${rel}:${toks[0].getRow()}`;
    const up = (i) => toks[i]?.getStr().toUpperCase();

    // var-COMP where var is TYPE <ddic structure/table>: COMP is a field of that DDIC type
    for (let i = 1; i + 1 < toks.length; i++) {
      if (toks[i].getStr() !== '-' || !adjacent(toks[i - 1], toks[i]) || !adjacent(toks[i], toks[i + 1])) continue;
      const before = toks[i - 2]; if (before && ['-', '->', '=>'].includes(before.getStr()) && adjacent(before, toks[i - 1])) continue;
      if (DASH_KEYWORDS.has(`${up(i - 1)}-${up(i + 1)}`)) continue;
      const ts = varDdic.get(up(i - 1)); if (!ts || ts.size !== 1) continue;
      const ty = [...ts][0];
      if (skipName(ty) || BUILTIN.has(ty) || !/^[\w/]+$/.test(toks[i + 1].getStr())) continue;
      comp(ref('TYPE', ty === 'SY' ? 'SYST' : ty, where), toks[i + 1].getStr(), where);
    }

    // CALL FUNCTION 'NAME'
    if (sn === 'CallFunction') {
      const fn = exprs(st, 'FunctionName')[0]?.concatTokens() ?? '';
      if (isLiteral(fn) && !skipName(strip(fn))) {
        const r = ref('FUNC', strip(fn), where);
        const fp = exprs(st, 'FunctionParameters')[0];
        let res = { params: [] };
        if (fp) {
          const ft = fp.getTokens(); const start = toks.indexOf(toks.find((x) => x === ft[0]));
          res = scanParams(toks, start, start + ft.length, 'I');
        } else if (toks.some((x) => /^PARAMETER-TABLE$/i.test(x.getStr()))) res = { params: [], dynamic: true };
        const rfc = toks.some((x) => /^(DESTINATION|STARTING|BACKGROUND)$/i.test(x.getStr()));
        r.calls.push({ where, ...res, rfc });
      }
    }

    // class component access: CLASS=>COMP, typed reference var->COMP
    for (let i = 0; i + 2 < toks.length; i++) {
      const arrow = toks[i + 1].getStr();
      if (arrow !== '=>' && arrow !== '->') continue;
      const prev = toks[i - 1]?.getStr();
      if (prev === '->' || prev === '=>' || prev === '-' || toks[i].getStr() === ')') continue;
      let cls = toks[i].getStr().toUpperCase();
      if (arrow === '->') {
        const ts = varType.get(cls);
        if (!ts || ts.size !== 1) continue;
        cls = [...ts][0];
      }
      if (skipName(cls) || BUILTIN.has(cls)) continue;
      const c = toks[i + 2].getStr();
      if (!/^[\w/~]+$/.test(c) || c === '*') continue;
      const r = ref('CLAS', cls, where);
      const e = comp(r, c, where);
      // the call's parameters
      const isCallStatement = sn === 'Call' && (i === 0 || (up(0) === 'CALL' && up(1) === 'METHOD' && i === 2));
      if (toks[i + 3]?.getStr() === '(' && adjacent(toks[i + 2], toks[i + 3])) {
        const close = matchParen(toks, i + 3);
        e.calls.push({ where, ...scanParams(toks, i + 4, close, 'I'), functional: !isCallStatement });
      } else if (up(0) === 'CALL' && up(1) === 'METHOD' && i === 2) {
        e.calls.push({ where, ...scanParams(toks, i + 3, toks.length - 1, 'I'), functional: false });
      } else {
        e.isAttribute = e.isAttribute ?? true;
      }
    }

    // class/interface names: CREATE OBJECT TYPE, CATCH, RAISE EXCEPTION TYPE, INHERITING FROM, INTERFACES
    if (!DEF_STATEMENTS.has(sn) || sn === 'ClassDefinition') {
      for (const en of ['ClassName', 'SuperClassName', 'InterfaceName']) {
        for (const e of exprs(st, en)) {
          const n = e.concatTokens();
          if (sn === 'ClassDefinition' && en === 'ClassName') continue;
          if (!skipName(n) && /^[\w/]+$/.test(n)) ref('CLAS', n, where);
        }
      }
    }
    if (sn === 'InterfaceDef') for (const t of toks.slice(1)) if (/^[\w/]+$/.test(t.getStr()) && !skipName(t.getStr())) { ref('CLAS', t.getStr(), where); break; }

    // TYPE names (REF TO class, DDIC, type-pool, tab-field, class=>type)
    for (const e of exprs(st, 'TypeName')) {
      const n = e.concatTokens().toUpperCase().replace(/\s+/g, '');
      if (/[()]/.test(n)) continue;
      if (n.includes('=>')) {
        const [cls, cmp] = n.split('=>');
        if (!skipName(cls)) comp(ref('CLAS', cls, where), cmp, where);
        continue;
      }
      const [head, ...rest] = n.split('-');
      const tab = head === 'SY' ? 'SYST' : head;
      if (skipName(tab) || BUILTIN.has(tab)) continue;
      const r = ref('TYPE', tab, where);
      if (rest.length) comp(r, rest[0], where);
    }

    // SQL
    if (/^(Select|SelectLoop|UpdateDatabase|InsertDatabase|ModifyDatabase|DeleteDatabase|OpenCursor)$/.test(sn)) {
      const tables = []; const alias = new Map();
      for (const src of exprs(st, 'SQLFromSource')) {
        const dt = exprs(src, 'DatabaseTable')[0]; if (!dt) continue;
        const n = dt.concatTokens().toUpperCase(); if (/[()]/.test(n)) continue;
        tables.push(n);
        const as = exprs(src, 'SQLAsName')[0]; alias.set((as ? as.concatTokens() : n).toUpperCase(), n);
        alias.set(n, n);
      }
      for (const dt of exprs(st, 'DatabaseTable')) {
        const n = dt.concatTokens().toUpperCase();
        if (!/[()]/.test(n) && !tables.includes(n)) { tables.push(n); alias.set(n, n); }
      }
      const std = tables.filter((n) => !skipName(n));
      for (const n of std) ref('DBTAB', n, where);
      if (std.length) {
        const words = toks.map((x) => x.getStr().toUpperCase()).join(' ');
        if (/ORDER BY PRIMARY KEY/.test(words)) for (const n of std) ref('DBTAB', n).orderByPk = where;
        for (const fe of exprs(st, 'SQLFieldName')) {
          const fn = fe.concatTokens().toUpperCase();
          if (fn === '*' || /[()]/.test(fn)) continue;
          if (fn.includes('~')) {
            const [a, fld] = fn.split('~'); const tab = alias.get(a);
            if (tab && !skipName(tab)) comp(ref('DBTAB', tab), fld, where);
          } else if (tables.length === 1) {
            if (std.length) comp(ref('DBTAB', std[0]), fn, where);
          } else for (const tab of std) comp(ref('DBTAB', tab), fn, where, { ambiguous: true });
        }
      }
    }

    // messages
    if (sn === 'Message') {
      const mc = exprs(st, 'MessageClass')[0]?.concatTokens();
      const ms = exprs(st, 'MessageSource')[0]?.concatTokens() ?? exprs(st, 'MessageTypeAndNumber')[0]?.concatTokens() ?? '';
      const num = /^[A-Z](\d{3})/i.exec(ms)?.[1];
      if (mc && !skipName(mc)) { const r = ref('MSAG', mc, where); if (num) comp(r, num, where); }
      const id = toks.findIndex((x) => x.getStr().toUpperCase() === 'ID');
      const nr = toks.findIndex((x) => x.getStr().toUpperCase() === 'NUMBER');
      if (id > 0 && isLiteral(toks[id + 1].getStr()) && !skipName(strip(toks[id + 1].getStr()))) {
        const r = ref('MSAG', strip(toks[id + 1].getStr()), where);
        if (nr > 0 && isLiteral(toks[nr + 1].getStr())) comp(r, strip(toks[nr + 1].getStr()), where);
      }
    }

    // programs
    if (sn === 'Submit') { const n = toks[1].getStr(); if (/^[\w/]+$/.test(n) && !skipName(n)) ref('PROG', n, where); }
    if (sn === 'Perform') {
      const p = toks.findIndex((x) => x.getStr().toUpperCase() === 'PROGRAM');
      if (p > 0 && /^[\w/]+$/.test(toks[p + 1].getStr()) && !skipName(toks[p + 1].getStr())) ref('PROG', toks[p + 1].getStr(), where);
    }
    if (sn === 'Include' && toks[1] && /^<?[\w/]+>?$/.test(toks[1].getStr()) && !skipName(toks[1].getStr().replace(/[<>]/g, ''))) {
      ref('PROG', toks[1].getStr(), where);
    }

    // transactions
    if (sn === 'CallTransaction' || sn === 'LeaveToTransaction') {
      const lit = toks.find((x, i) => i > 1 && isLiteral(x.getStr()));
      const n = lit && strip(lit.getStr());
      if (n && toks.indexOf(lit) <= 3 && !skipName(n)) ref('TRAN', n, where);
    }

    // authorization objects and fields
    if (sn === 'AuthorityCheck') {
      const o = toks.findIndex((x) => x.getStr().toUpperCase() === 'OBJECT');
      if (o > 0 && isLiteral(toks[o + 1].getStr()) && !skipName(strip(toks[o + 1].getStr()))) {
        const r = ref('AUTH', strip(toks[o + 1].getStr()), where);
        toks.forEach((x, i) => { if (x.getStr().toUpperCase() === 'ID' && isLiteral(toks[i + 1]?.getStr() ?? '')) comp(r, strip(toks[i + 1].getStr()), where); });
      }
    }

    // transformations
    if (sn === 'CallTransformation') {
      const n = toks[2]?.getStr();
      if (n && /^[\w/]+$/.test(n) && n.toUpperCase() !== 'ID' && !skipName(n)) ref('XSLT', n, where);
    }

    // type-pool members (abap_true, icon_xxx, trwbo_request ...)
    if (sn !== 'TypePools') {
      for (const t of toks) {
        const s = t.getStr().toUpperCase();
        const m = /^([A-Z0-9]+)_\w+$/.exec(s);
        if (m && pools.has(m[1]) && !locals.has(s)) comp(ref('TYPG', m[1], where), s, where);
      }
    }
    if (sn === 'TypePools') for (const p of poolNames(toks)) ref('TYPG', p, where);
  }
}

// ---------------------------------------------------------------- pass 3: references in abapGit XML (DDIC, FM signatures, auth)
const tagv = (block, tag) => new RegExp(`<${tag}>([^<]*)</${tag}>`).exec(block)?.[1];
const blocks = (text, tag) => text.match(new RegExp(`<${tag}>[\\s\\S]*?</${tag}>`, 'g')) ?? [];
for (const fpath of files.filter((x) => x.endsWith('.xml'))) {
  const text = readFileSync(fpath, 'utf8');
  const rel = relative(SRC_ROOT, fpath);
  const at = (b) => `${rel}:${text.slice(0, text.indexOf(b)).split('\n').length}`;
  const typeRef = (n, where, cmp) => {
    if (!n) return;
    n = n.toUpperCase();
    if (skipName(n) || BUILTIN.has(n)) return;
    const r = ref('TYPE', n, where); if (cmp) comp(r, cmp, where);
  };
  for (const b of blocks(text, 'DD03P')) { // table/structure fields
    const w = at(b); const fld = tagv(b, 'FIELDNAME') ?? '';
    if (/^\.(INCLU|APPEND)/.test(fld)) typeRef(tagv(b, 'PRECFIELD'), w);
    else typeRef(tagv(b, 'ROLLNAME'), w);
    for (const t of ['CHECKTABLE', 'REFTABLE']) { const n = tagv(b, t); if (n && n !== '*' && !skipName(n)) { const r = ref('DBTAB', n, w); if (t === 'REFTABLE' && tagv(b, 'REFFIELD')) comp(r, tagv(b, 'REFFIELD'), w); } }
    const sh = tagv(b, 'SHLPNAME'); if (sh && !skipName(sh)) ref('SHLP', sh, w);
  }
  for (const b of blocks(text, 'DD04V')) { // data elements
    const w = at(b);
    const d = tagv(b, 'DOMNAME'); if (d && !skipName(d)) ref('DOMA', d, w);
    const sh = tagv(b, 'SHLPNAME'); if (sh && !skipName(sh)) ref('SHLP', sh, w);
  }
  for (const b of blocks(text, 'DD01V')) { // domains
    const w = at(b);
    const et = tagv(b, 'ENTITYTAB'); if (et && !skipName(et)) ref('DBTAB', et, w);
    const ce = tagv(b, 'CONVEXIT');
    if (ce && !skipName(ce)) for (const s of ['INPUT', 'OUTPUT']) ref('FUNC', `CONVERSION_EXIT_${ce}_${s}`, w);
  }
  for (const b of blocks(text, 'DD40V')) { const k = tagv(b, 'ROWKIND'); if (k) typeRef(tagv(b, 'ROWTYPE'), at(b)); }
  for (const b of blocks(text, 'DD26V')) { const n = tagv(b, 'TABNAME'); if (n && !skipName(n)) ref('DBTAB', n, at(b)); }
  for (const b of blocks(text, 'DD27P')) {
    const n = tagv(b, 'TABNAME'); const fld = tagv(b, 'FIELDNAME');
    if (n && fld && !skipName(n) && fld !== '*') comp(ref('DBTAB', n, at(b)), fld, at(b));
  }
  for (const sect of ['RSIMP', 'RSEXP', 'RSCHA', 'RSTBL']) { // function module signatures
    for (const b of blocks(text, sect)) {
      const w = at(b);
      if (tagv(b, 'REF_CLASS') === 'X') { const c = tagv(b, 'TYP'); if (c && !skipName(c)) ref('CLAS', c, w); continue; }
      typeRef(tagv(b, 'TYP'), w);
      typeRef(tagv(b, 'DBSTRUCT'), w);
      const dbf = tagv(b, 'DBFIELD');
      if (dbf) { const [t, fld] = dbf.split('-'); typeRef(t, w, fld); }
    }
  }
  if (fpath.endsWith('.suso.xml')) {
    for (const m of text.matchAll(/<FIEL\d>([^<]+)<\/FIEL\d>/g)) if (!skipName(m[1])) ref('AUTHFLD', m[1], `${rel}`);
  }
}

// a pool-prefixed TYPE name (abap_bool, but also the DDIC data element abap_boolean) stays a TYPE
// candidate: the comparison settles it on the reference system (DDIC first, then the pool)
const isPoolMember = (n) => { const m = /^([A-Z0-9]+)_/.exec(n); return !!(m && pools.has(m[1])); };

const counts = KINDS.map((k) => `${k} ${refs[k].size}`).join(', ');
console.log(`Extracted static standard references: ${counts}`);
if (flag('extract-only')) {
  for (const k of KINDS) for (const [n, r] of refs[k]) console.log(k, n, [...r.comps.keys()].join(' '));
  process.exit(0);
}

// ---------------------------------------------------------------- RFC
function loadEnv() {
  const p = join(root, '.env');
  if (existsSync(p) && process.loadEnvFile) process.loadEnvFile(p);
}
function loadNodeRfc() {
  try { return createRequire(import.meta.url)('node-rfc'); } catch { /* try the global install */ }
  try {
    const g = execSync('npm root -g', { encoding: 'utf8' }).trim();
    return createRequire(join(g, 'noop.js'))('node-rfc');
  } catch (e) {
    console.error('node-rfc not found. Install the SAP NW RFC SDK and `npm install -g node-rfc` (or locally).');
    console.error(e.message);
    process.exit(2);
  }
}
function connParams(prefix) {
  const e = (k) => process.env[prefix + k];
  const p = { ashost: e('ASHOST'), sysnr: e('INSTANCE') || e('SYSNR') || '00', client: e('CLIENT'), user: e('USER'), passwd: e('PASSWORD'), lang: e('LANGUAGE') || 'EN' };
  if (e('SAPROUTER')) p.saprouter = e('SAPROUTER');
  const missing = ['ashost', 'client', 'user', 'passwd'].filter((k) => !p[k]);
  if (missing.length) { console.error(`Missing ${prefix}* connection settings: ${missing.join(', ')}`); process.exit(2); }
  return p;
}

class Sys {
  constructor(label, client) { this.label = label; this.c = client; }
  async read(table, fields, where = []) {
    let r;
    try {
      r = await this.c.call('RFC_READ_TABLE', {
        QUERY_TABLE: table, DELIMITER: '\u0001', FIELDS: fields.map((f) => ({ FIELDNAME: f })), OPTIONS: where.map((t) => ({ TEXT: t })),
      });
    } catch (e) {
      throw new Error(`${this.label || 'RFC'}: RFC_READ_TABLE ${table} failed: ${e.key ?? e.message}`);
    }
    return r.DATA.map((d) => {
      const v = d.WA.split('\u0001'); const o = {};
      r.FIELDS.forEach((f, i) => { o[f.FIELDNAME] = (v[i] ?? '').trim(); });
      return o;
    });
  }
  // SELECT fields FROM table WHERE key IN values [AND extra], batched (RFC_READ_TABLE lines <= 72 chars)
  async readIn(table, fields, key, values, extra) {
    const out = [];
    const vals = [...new Set(values)];
    for (let i = 0; i < vals.length; i += 40) {
      const chunk = vals.slice(i, i + 40);
      const where = [];
      if (extra) where.push(`${extra} AND`);
      where.push(`${key} IN (`);
      chunk.forEach((v, j) => where.push(`'${v.replace(/'/g, "''")}'${j < chunk.length - 1 ? ',' : ''}`));
      where.push(')');
      out.push(...await this.read(table, fields, where));
    }
    return out;
  }
  async fieldInfo(tab) {
    try {
      const r = await this.c.call('DDIF_FIELDINFO_GET', { TABNAME: tab, ALL_TYPES: 'X', LANGU: 'E' });
      return r.DFIES_TAB.map((d) => ({ name: d.FIELDNAME, inttype: d.INTTYPE, leng: String(Number(d.LENG)), decimals: String(Number(d.DECIMALS)), rollname: d.ROLLNAME }));
    } catch { return null; }
  }
  async source(prog) {
    try {
      const r = await this.c.call('RPY_PROGRAM_READ', { PROGRAM_NAME: prog, WITH_LOWERCASE: 'X', WITH_INCLUDELIST: '', ONLY_SOURCE: 'X' });
      return (r.SOURCE_EXTENDED?.length ? r.SOURCE_EXTENDED : r.SOURCE).map((l) => l.LINE);
    } catch { return null; }
  }
}

// Everything the comparison needs about one system.
async function inspect(sys) {
  const info = { func: new Map(), clas: new Map(), ddic: new Map(), fields: new Map(), typg: new Map(), exists: {} };
  const names = (k) => [...refs[k].keys()];

  // function modules + parameters
  const fnames = names('FUNC');
  for (const r of await sys.readIn('TFDIR', ['FUNCNAME', 'FMODE'], 'FUNCNAME', fnames)) info.func.set(r.FUNCNAME, { fmode: r.FMODE, params: new Map() });
  for (const r of await sys.readIn('FUPARAREF', ['FUNCNAME', 'PARAMETER', 'PARAMTYPE', 'STRUCTURE', 'OPTIONAL', 'DEFAULTVAL'], 'FUNCNAME', [...info.func.keys()], "R3STATE = 'A'")) {
    info.func.get(r.FUNCNAME)?.params.set(r.PARAMETER, { type: r.PARAMTYPE, structure: r.STRUCTURE, optional: r.OPTIONAL === 'X' || r.DEFAULTVAL !== '' });
  }

  // DDIC: TYPE names, DB tables, class/interface names used as TYPE REF TO
  const ddicNames = [...new Set([...names('TYPE'), ...names('DBTAB')])];
  for (const r of await sys.readIn('DD02L', ['TABNAME', 'TABCLASS'], 'TABNAME', ddicNames, "AS4LOCAL = 'A'")) info.ddic.set(r.TABNAME, { kind: 'TABL', tabclass: r.TABCLASS });
  for (const r of await sys.readIn('DD04L', ['ROLLNAME', 'DATATYPE', 'LENG', 'DECIMALS', 'REFKIND'], 'ROLLNAME', ddicNames, "AS4LOCAL = 'A'")) {
    if (!info.ddic.has(r.ROLLNAME)) info.ddic.set(r.ROLLNAME, { kind: 'DTEL', sig: r.REFKIND === 'R' ? 'REF' : `${r.DATATYPE} ${Number(r.LENG)} ${Number(r.DECIMALS)}` });
  }
  for (const r of await sys.readIn('DD40L', ['TYPENAME', 'ROWTYPE', 'ROWKIND', 'DATATYPE', 'LENG'], 'TYPENAME', ddicNames, "AS4LOCAL = 'A'")) {
    if (!info.ddic.has(r.TYPENAME)) info.ddic.set(r.TYPENAME, { kind: 'TTYP', sig: `${r.ROWKIND} ${r.ROWTYPE || r.DATATYPE + ' ' + Number(r.LENG)}` });
  }
  // fields of the structures/tables whose fields matter
  for (const n of ddicNames) {
    const d = info.ddic.get(n);
    if (d?.kind === 'TABL') info.fields.set(n, await sys.fieldInfo(n));
  }

  // classes / interfaces: existence, hierarchy, components, method parameters
  const clsSeen = new Set(); let todo = [...names('CLAS'), ...names('TYPE')];
  while (todo.length) {
    const batch = [...new Set(todo)].filter((n) => !clsSeen.has(n)); todo = [];
    if (!batch.length) break;
    batch.forEach((n) => clsSeen.add(n));
    const found = await sys.readIn('SEOCLASS', ['CLSNAME', 'CLSTYPE'], 'CLSNAME', batch);
    for (const r of found) info.clas.set(r.CLSNAME, { clstype: r.CLSTYPE, parents: [], intfs: [], comps: new Set(), methods: new Map() });
    const fnd = found.map((r) => r.CLSNAME);
    if (!fnd.length) break;
    for (const r of await sys.readIn('SEOMETAREL', ['CLSNAME', 'REFCLSNAME', 'RELTYPE'], 'CLSNAME', fnd, "VERSION = '1'")) {
      const c = info.clas.get(r.CLSNAME);
      if (r.RELTYPE === '2') c.parents.push(r.REFCLSNAME); else if (r.RELTYPE === '1' || r.RELTYPE === '0') c.intfs.push(r.REFCLSNAME);
      todo.push(r.REFCLSNAME);
    }
    for (const r of await sys.readIn('SEOCOMPO', ['CLSNAME', 'CMPNAME', 'CMPTYPE'], 'CLSNAME', fnd)) info.clas.get(r.CLSNAME).comps.add(r.CMPNAME);
    for (const r of await sys.readIn('SEOSUBCODF', ['CLSNAME', 'CMPNAME', 'SCONAME', 'PARDECLTYP', 'TYPE', 'PAROPTIONL', 'PARVALUE'], 'CLSNAME', fnd, "VERSION = '1'")) {
      const c = info.clas.get(r.CLSNAME);
      if (!c.methods.has(r.CMPNAME)) c.methods.set(r.CMPNAME, new Map());
      c.methods.get(r.CMPNAME).set(r.SCONAME, { decl: r.PARDECLTYP, type: r.TYPE, optional: r.PAROPTIONL === 'X' || r.PARVALUE !== '' });
    }
  }

  // type pools: member names declared in the pool source (and its includes)
  for (const p of names('TYPG')) {
    const seen = new Set(); let text = null; const queue = [`%_C${p}`];
    while (queue.length) {
      const prog = queue.shift(); if (seen.has(prog)) continue; seen.add(prog);
      const src = await sys.source(prog); if (!src) continue;
      text = (text ?? '') + '\n' + src.join('\n');
      for (const l of src) { const m = /^\s*include\s+([\w/<>]+)\s*\./i.exec(l); if (m) queue.push(m[1].replace(/[<>]/g, '').toUpperCase()); }
    }
    info.typg.set(p, text === null ? null : new Set((text.toUpperCase().replace(/^\*.*$/gm, '').replace(/".*$/gm, '').match(/[A-Z0-9_/]+/g) ?? [])));
  }

  // plain existence lists
  const ex = async (k, table, key, fields, extra) => { info.exists[k] = new Set((await sys.readIn(table, fields ?? [key], key, names(k), extra)).map((r) => r[key])); };
  await ex('DOMA', 'DD01L', 'DOMNAME', null, "AS4LOCAL = 'A'");
  await ex('SHLP', 'DD30L', 'SHLPNAME', null, "AS4LOCAL = 'A'");
  await ex('PROG', 'TRDIR', 'NAME');
  await ex('TRAN', 'TSTC', 'TCODE');
  await ex('AUTHFLD', 'AUTHX', 'FIELDNAME');
  await ex('XSLT', 'TADIR', 'OBJ_NAME', null, "PGMID = 'R3TR' AND OBJECT = 'XSLT'");
  info.msag = new Map();
  for (const r of await sys.readIn('T100A', ['ARBGB'], 'ARBGB', names('MSAG'))) info.msag.set(r.ARBGB, new Set());
  for (const r of await sys.readIn('T100', ['ARBGB', 'MSGNR'], 'ARBGB', [...info.msag.keys()], "SPRSL = 'E'")) info.msag.get(r.ARBGB).add(r.MSGNR);
  info.auth = new Map();
  for (const r of await sys.readIn('TOBJ', ['OBJCT', 'FIEL1', 'FIEL2', 'FIEL3', 'FIEL4', 'FIEL5', 'FIEL6', 'FIEL7', 'FIEL8', 'FIEL9', 'FIEL0'], 'OBJCT', names('AUTH'))) {
    info.auth.set(r.OBJCT, new Set(Object.entries(r).filter(([k, v]) => k !== 'OBJCT' && v).map(([, v]) => v)));
  }
  return info;
}

// Class component lookup through the hierarchy: returns the class that defines it, or null.
function findComp(info, cls, cmp, seen = new Set()) {
  const c = info.clas.get(cls); if (!c || seen.has(cls)) return null; seen.add(cls);
  if (cmp.includes('~')) {
    const [intf, m] = cmp.split('~');
    return findComp(info, intf, m, seen);
  }
  if (c.comps.has(cmp)) return { cls, cmp };
  for (const p of [...c.parents, ...c.intfs]) { const r = findComp(info, p, cmp, seen); if (r) return r; }
  return null;
}

// ---------------------------------------------------------------- comparison
const findings = [];
const add = (status, kind, name, detail, message, where) => findings.push({
  id: `${kind} ${name}${detail ? ` > ${detail}` : ''}`, status, kind, name, detail, message, where: [...(where ?? [])],
});

function compare(ref0, tgt) {
  // FUNC
  for (const [n, r] of refs.FUNC) {
    const a = ref0.func.get(n); const b = tgt.func.get(n);
    if (!a) { add('UNRESOLVED', 'FUNC', n, null, 'function module not found on the reference system', r.where); continue; }
    if (!b) { add('MISSING', 'FUNC', n, null, 'function module does not exist', r.where); continue; }
    let issues = 0;
    const passed = new Set(); const done = new Set(); let dynamic = false;
    for (const call of r.calls) {
      if (call.dynamic) dynamic = true;
      if (call.rfc && b.fmode !== 'R' && !done.has('RFC')) { done.add('RFC'); issues++; add('DIFFERENT', 'FUNC', n, 'remote', `called with DESTINATION/STARTING NEW TASK but not remote-enabled (FMODE '${b.fmode}', reference '${a.fmode}')`, [call.where]); }
      for (const p of call.params) {
        passed.add(p.name);
        if (done.has(p.name)) continue; done.add(p.name);
        const pa = a.params.get(p.name); const pb = b.params.get(p.name);
        if (!pa) { issues++; add('UNRESOLVED', 'FUNC', n, p.name, 'parameter not found on the reference system', [call.where]); continue; }
        if (!pb) {
          issues++;
          if (p.section === 'X') add('DIFFERENT', 'FUNC', n, p.name, 'exception does not exist (never raised there; the EXCEPTIONS entry is ignored)', [call.where]);
          else add('MISSING', 'FUNC', n, p.name, `parameter does not exist (runtime CALL_FUNCTION_PARM_UNKNOWN)`, [call.where]);
        } else if (pa.structure !== pb.structure) { issues++; add('DIFFERENT', 'FUNC', n, p.name, `parameter typed '${pb.structure}' instead of '${pa.structure}'`, [call.where]); }
      }
    }
    if (r.calls.length && !dynamic) {
      for (const [pn, pb] of b.params) {
        if (pb.optional || pb.type === 'E' || pb.type === 'X' || passed.has(pn)) continue;
        const pa = a.params.get(pn);
        if (pa && !pa.optional) continue; // mandatory on the reference too: the call would fail there as well
        issues++; add('MISSING', 'FUNC', n, pn, 'mandatory parameter on this release, not passed by the code', r.where);
      }
    }
    if (!issues) add('OK', 'FUNC', n, null, '', r.where);
  }

  // CLAS
  for (const [n, r] of refs.CLAS) {
    const a = ref0.clas.get(n); const b = tgt.clas.get(n);
    if (!a) { add('UNRESOLVED', 'CLAS', n, null, 'class/interface not found on the reference system', r.where); continue; }
    if (!b) { add('MISSING', 'CLAS', n, null, `${a.clstype === '1' ? 'interface' : 'class'} does not exist`, r.where); continue; }
    let issues = 0;
    for (const [cn, e] of r.comps) {
      const fa = findComp(ref0, n, cn); const fb = findComp(tgt, n, cn);
      if (!fa) { issues++; add('UNRESOLVED', 'CLAS', n, cn, 'component not found on the reference system', e.where); continue; }
      if (!fb) { issues++; add('MISSING', 'CLAS', n, cn, 'component does not exist', e.where); continue; }
      const ma = ref0.clas.get(fa.cls)?.methods.get(fa.cmp); const mb = tgt.clas.get(fb.cls)?.methods.get(fb.cmp);
      if (!e.calls.length || !ma) continue;
      const passed = new Set(); let positional = false; let functional = false; let dynamic = false;
      for (const call of e.calls) {
        positional ||= call.positional; functional ||= call.functional; dynamic ||= !!call.dynamic;
        for (const p of call.params) {
          if (passed.has(p.name)) continue; passed.add(p.name);
          if (p.section === 'X') continue;
          const pa = ma.get(p.name); const pb = mb?.get(p.name);
          if (!pa) continue; // our parse could not tie it to a parameter; the reference activates anyway
          if (!pb) { issues++; add('MISSING', 'CLAS', n, `${cn}(${p.name})`, 'method parameter does not exist', [call.where]); }
          else if (pa.type !== pb.type) { issues++; add('DIFFERENT', 'CLAS', n, `${cn}(${p.name})`, `parameter typed '${pb.type}' instead of '${pa.type}'`, [call.where]); }
        }
      }
      if (mb) {
        if (functional && [...ma.values()].some((p) => p.decl === '3') && ![...mb.values()].some((p) => p.decl === '3')) {
          issues++; add('MISSING', 'CLAS', n, `${cn}(RETURNING)`, 'method has no RETURNING parameter, but is called functionally', e.where);
        }
        if (!positional && !dynamic) {
          for (const [pn, pb] of mb) {
            if (pb.optional || pb.decl === '1' || pb.decl === '3' || passed.has(pn)) continue;
            const pa = ma.get(pn); if (pa && !pa.optional) continue;
            issues++; add('MISSING', 'CLAS', n, `${cn}(${pn})`, 'mandatory method parameter on this release, not passed by the code', e.where);
          }
        }
      }
    }
    if (!issues) add('OK', 'CLAS', n, null, '', r.where);
  }

  // TYPE (DDIC types; class names used as TYPE REF TO are checked as classes)
  const fieldDiff = (kind, n, r) => {
    let issues = 0;
    const fa = ref0.fields.get(n); const fb = tgt.fields.get(n);
    if (!fa || !fb) return 0;
    const ma = new Map(fa.map((x) => [x.name, x])); const mb = new Map(fb.map((x) => [x.name, x]));
    for (const [f, e] of r.comps) {
      const x = ma.get(f); const y = mb.get(f);
      if (!x) { if (!e.ambiguous) { issues++; add('UNRESOLVED', kind, n, f, 'field not found on the reference system', e.where); } continue; }
      if (!y) { issues++; add('MISSING', kind, n, f, 'field does not exist', e.where); } else if (x.inttype !== y.inttype || x.leng !== y.leng || x.decimals !== y.decimals) {
        issues++; add('DIFFERENT', kind, n, f, `field is ${y.inttype}(${y.leng},${y.decimals}) instead of ${x.inttype}(${x.leng},${x.decimals})`, e?.where ?? r.where);
      }
    }
    return issues;
  };
  for (const [n, r] of refs.TYPE) {
    const a = ref0.ddic.get(n); const b = tgt.ddic.get(n);
    if (!a) {
      if (ref0.clas.has(n)) {
        if (!tgt.clas.has(n)) add('MISSING', 'TYPE', n, null, 'class/interface (TYPE REF TO) does not exist', r.where);
        else add('OK', 'TYPE', n, null, '', r.where);
      } else if (isPoolMember(n) && ref0.typg.get(/^([A-Z0-9]+)_/.exec(n)[1])?.has(n)) {
        // a type-pool type: checked (and counted) under TYPG
      } else add('UNRESOLVED', 'TYPE', n, null, 'no DDIC type, class or type-pool member of this name on the reference system', r.where);
      continue;
    }
    if (!b) { add('MISSING', 'TYPE', n, null, `${a.kind === 'TABL' ? 'structure/table' : a.kind === 'DTEL' ? 'data element' : 'table type'} does not exist`, r.where); continue; }
    if (a.kind !== b.kind) { add('DIFFERENT', 'TYPE', n, null, `is a ${b.kind} instead of a ${a.kind}`, r.where); continue; }
    let issues = 0;
    if (a.sig !== b.sig) { issues++; add('DIFFERENT', 'TYPE', n, null, `${a.kind} is '${b.sig}' instead of '${a.sig}'`, r.where); }
    if (a.kind === 'TABL') issues += fieldDiff('TYPE', n, r);
    if (!issues) add('OK', 'TYPE', n, null, '', r.where);
  }

  // DBTAB
  for (const [n, r] of refs.DBTAB) {
    const a = ref0.ddic.get(n); const b = tgt.ddic.get(n);
    if (!a || a.kind !== 'TABL') { add('UNRESOLVED', 'DBTAB', n, null, 'database table/view not found on the reference system', r.where); continue; }
    if (!b || b.kind !== 'TABL') { add('MISSING', 'DBTAB', n, null, 'database table/view does not exist', r.where); continue; }
    let issues = 0;
    if (r.orderByPk && b.tabclass === 'VIEW') { issues++; add('MISSING', 'DBTAB', n, 'ORDER BY PRIMARY KEY', 'is a view on this release: ORDER BY PRIMARY KEY does not compile', [r.orderByPk]); }
    if (a.tabclass !== b.tabclass) { issues++; add('DIFFERENT', 'DBTAB', n, null, `table class ${b.tabclass} instead of ${a.tabclass}`, r.where); }
    issues += fieldDiff('DBTAB', n, r);
    if (!issues) add('OK', 'DBTAB', n, null, '', r.where);
  }

  // TYPG
  for (const [n, r] of refs.TYPG) {
    const a = ref0.typg.get(n); const b = tgt.typg.get(n);
    if (!a) { add('UNRESOLVED', 'TYPG', n, null, 'type pool not found on the reference system', r.where); continue; }
    if (!b) { add('MISSING', 'TYPG', n, null, 'type pool does not exist', r.where); continue; }
    let issues = 0;
    for (const [m, e] of r.comps) {
      if (!a.has(m)) continue; // not a pool member (a variable that happens to share the prefix)
      if (!b.has(m)) { issues++; add('MISSING', 'TYPG', n, m, 'type-pool member does not exist', e.where); }
    }
    if (!issues) add('OK', 'TYPG', n, null, '', r.where);
  }

  // plain existence
  const LABEL = { DOMA: 'domain', SHLP: 'search help', PROG: 'program/include', TRAN: 'transaction', AUTHFLD: 'authorization field', XSLT: 'transformation' };
  for (const k of Object.keys(LABEL)) {
    for (const [n, r] of refs[k]) {
      const nn = n.replace(/[<>]/g, '');
      if (!ref0.exists[k].has(nn) && !ref0.exists[k].has(n)) add('UNRESOLVED', k, n, null, `${LABEL[k]} not found on the reference system`, r.where);
      else if (!tgt.exists[k].has(nn) && !tgt.exists[k].has(n)) add('MISSING', k, n, null, `${LABEL[k]} does not exist`, r.where);
      else add('OK', k, n, null, '', r.where);
    }
  }

  // MSAG
  for (const [n, r] of refs.MSAG) {
    const a = ref0.msag.get(n); const b = tgt.msag.get(n);
    if (!a) { add('UNRESOLVED', 'MSAG', n, null, 'message class not found on the reference system', r.where); continue; }
    if (!b) { add('MISSING', 'MSAG', n, null, 'message class does not exist', r.where); continue; }
    let issues = 0;
    for (const [m, e] of r.comps) if (a.has(m) && !b.has(m)) { issues++; add('MISSING', 'MSAG', n, m, 'message number does not exist', e.where); }
    if (!issues) add('OK', 'MSAG', n, null, '', r.where);
  }

  // AUTH
  for (const [n, r] of refs.AUTH) {
    const a = ref0.auth.get(n); const b = tgt.auth.get(n);
    if (!a) { add('UNRESOLVED', 'AUTH', n, null, 'authorization object not found on the reference system', r.where); continue; }
    if (!b) { add('MISSING', 'AUTH', n, null, 'authorization object does not exist', r.where); continue; }
    let issues = 0;
    for (const [fld, e] of r.comps) if (a.has(fld) && !b.has(fld)) { issues++; add('MISSING', 'AUTH', n, fld, 'authorization field not part of the object', e.where); }
    if (!issues) add('OK', 'AUTH', n, null, '', r.where);
  }
}

// ---------------------------------------------------------------- acknowledgements
function loadAcks() {
  if (!existsSync(ACK_FILE)) return [];
  const j = JSON.parse(readFileSync(ACK_FILE, 'utf8'));
  const list = j.acknowledged ?? [];
  for (const a of list) {
    if (!a.id || !a.reason) throw new Error(`${ACK_FILE}: every entry needs "id" and "reason" (${JSON.stringify(a)})`);
    const esc = a.id.replace(/[.+?^${}()|[\]\\]/g, '\\$&').replace(/\*/g, '.*');
    a.re = new RegExp(`^${esc}$`, 'i'); a.used = 0;
  }
  return list;
}

// ---------------------------------------------------------------- main
loadEnv();
const noderfc = loadNodeRfc();
const open = async (prefix) => {
  const c = new noderfc.Client(connParams(prefix));
  try { await c.open(); } catch (e) { console.error(`Cannot log on to ${prefix}* system: ${e.message ?? JSON.stringify(e)}`); process.exit(2); }
  const si = (await c.call('RFC_SYSTEM_INFO', {})).RFCSI_EXPORT;
  const cv = await new Sys('', c).read('CVERS', ['COMPONENT', 'RELEASE', 'EXTRELEASE'], ["COMPONENT = 'SAP_BASIS'"]);
  return new Sys(`${si.RFCSYSID} (SAP_BASIS ${cv[0]?.RELEASE} SP ${cv[0]?.EXTRELEASE})`, c);
};
const [refSys, tgtSys] = await Promise.all([open('SAP_'), open('BACKWARDS_CHECK_SAP_')]);
console.log(`Reference system: ${refSys.label}`);
console.log(`Backwards system: ${tgtSys.label}`);
const t0 = Date.now();
const [refInfo, tgtInfo] = await Promise.all([inspect(refSys), inspect(tgtSys)]);
await Promise.all([refSys.c.close(), tgtSys.c.close()]);
compare(refInfo, tgtInfo);

const acks = loadAcks();
for (const f of findings) {
  if (f.status !== 'MISSING' && f.status !== 'DIFFERENT') continue;
  const a = acks.find((x) => x.re.test(f.id) && (!x.status || x.status.toUpperCase() === f.status));
  if (a) { a.used++; f.ackOf = f.status; f.status = 'ACK'; f.reason = a.reason; }
}
const shown = findings.filter((f) => !ONLY || ONLY.includes(f.kind));

const loc = (f) => (f.where.length ? `  (${f.where.slice(0, 2).join(', ')}${f.where.length > 2 ? `, +${f.where.length - 2}` : ''})` : '');
const section = (status, title, line) => {
  const l = shown.filter((f) => f.status === status);
  if (!l.length) return;
  console.log(`\n${title} (${l.length})`);
  for (const f of l.sort((x, y) => x.id.localeCompare(y.id))) console.log(line(f));
};
section('MISSING', 'MISSING on the backwards system', (f) => `  [${f.id}] ${f.message}${loc(f)}`);
section('DIFFERENT', 'DIFFERENT on the backwards system', (f) => `  [${f.id}] ${f.message}${loc(f)}`);
section('UNRESOLVED', 'UNRESOLVED (not on the reference system either; does not fail the run)', (f) => `  [${f.id}] ${f.message}${loc(f)}`);
if (VERBOSE) {
  section('ACK', 'ACKNOWLEDGED', (f) => `  [${f.id}] ${f.ackOf}: ${f.message} -- ${f.reason}`);
  section('OK', 'OK', (f) => `  [${f.id}]`);
}
const stale = acks.filter((a) => !a.used);
if (stale.length) {
  console.log(`\nSTALE acknowledgements (match nothing any more, remove them from ${relative(root, ACK_FILE)}):`);
  for (const a of stale) console.log(`  [${a.id}] ${a.reason}`);
}

// summary
const STATUSES = ['OK', 'MISSING', 'DIFFERENT', 'ACK', 'UNRESOLVED'];
const kinds = KINDS.filter((k) => shown.some((f) => f.kind === k));
const pad = (s, n) => String(s).padEnd(n); const padl = (s, n) => String(s).padStart(n);
console.log(`\nSummary: ${refSys.label} -> ${tgtSys.label}  (${((Date.now() - t0) / 1000).toFixed(1)}s)`);
console.log(`  ${pad('kind', 8)}${STATUSES.map((s) => padl(s, 11)).join('')}${padl('total', 8)}`);
const tot = Object.fromEntries(STATUSES.map((s) => [s, 0]));
for (const k of kinds) {
  const row = STATUSES.map((s) => shown.filter((f) => f.kind === k && f.status === s).length);
  row.forEach((v, i) => { tot[STATUSES[i]] += v; });
  console.log(`  ${pad(k, 8)}${row.map((v) => padl(v || '.', 11)).join('')}${padl(row.reduce((x, y) => x + y, 0), 8)}`);
}
console.log(`  ${pad('total', 8)}${STATUSES.map((s) => padl(tot[s], 11)).join('')}${padl(Object.values(tot).reduce((x, y) => x + y, 0), 8)}`);

if (opt('json')) writeFileSync(opt('json'), JSON.stringify({ reference: refSys.label, backwards: tgtSys.label, findings: shown }, null, 2));
const openIssues = tot.MISSING + tot.DIFFERENT;
if (flag('ack-template') && openIssues) {
  console.log('\nAck template (fill in each reason, then add to the "acknowledged" list):');
  console.log(JSON.stringify(shown.filter((f) => f.status === 'MISSING' || f.status === 'DIFFERENT').map((f) => ({ id: f.id, status: f.status, reason: 'TODO' })), null, 2));
}
console.log(openIssues ? `\n${openIssues} open finding(s): not compatible with ${tgtSys.label} until fixed or acknowledged.` : `\nCompatible with ${tgtSys.label}.`);
process.exit(openIssues ? 1 : 0);
