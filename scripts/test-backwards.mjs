#!/usr/bin/env node
// Backwards-compatibility check of the published trm-server "rc" against a real old-release
// SAP system, over RFC.
//
// The install of a TRM package aborts when one of the SAP entries of its manifest (sapEntries,
// generated at publish from the dependencies found on the source system) is missing on the
// target system. This script reads the sapEntries of the "rc" version from the public registry
// and checks every one of them on the BACKWARDS system (env BACKWARDS_CHECK_SAP_*), the oldest
// release trm-server must install on. There are no exceptions: an entry that is missing there
// fails the run, because it fails the install. An object the code only uses when it exists
// must be referenced dynamically, so that it never becomes a SAP entry.
//
// Usage: npm run test-backwards [-- --verbose]
//
// The backwards system is reached over RFC only (ADT/ARC-1 do not exist on old releases), with
// open-rfc (devDependency, SDK-free, node-rfc compatible Client): `npm install` is enough.
// Connection (env or .env): BACKWARDS_CHECK_SAP_ASHOST, BACKWARDS_CHECK_SAP_INSTANCE (or SYSNR,
// default 00), BACKWARDS_CHECK_SAP_CLIENT, BACKWARDS_CHECK_SAP_USER, BACKWARDS_CHECK_SAP_PASSWORD,
// BACKWARDS_CHECK_SAP_LANGUAGE. Direct application-server connection only: open-rfc does not
// support SAProuter or a message server.
// Exit code 1 when a SAP entry is missing, 2 on a setup error.

import { existsSync } from 'node:fs';
import { join, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';
import { Client } from 'open-rfc';

const root = join(dirname(fileURLToPath(import.meta.url)), '..');
const VERBOSE = process.argv.slice(2).includes('--verbose');
const PACKAGE = 'trm-server';
const VERSION = 'rc';
const REGISTRY = 'https://trmregistry.com/registry';
const PREFIX = 'BACKWARDS_CHECK_SAP_';

// ---------------------------------------------------------------- RFC
function loadEnv() {
  const p = join(root, '.env');
  if (existsSync(p) && process.loadEnvFile) process.loadEnvFile(p);
}
function connParams(prefix) {
  const e = (k) => process.env[prefix + k];
  const p = { ashost: e('ASHOST'), sysnr: e('INSTANCE') || e('SYSNR') || '00', client: e('CLIENT'), user: e('USER'), passwd: e('PASSWORD'), lang: e('LANGUAGE') || 'EN' };
  const missing = ['ashost', 'client', 'user', 'passwd'].filter((k) => !p[k]);
  if (missing.length) { console.error(`Missing ${prefix}* connection settings: ${missing.join(', ')}`); process.exit(2); }
  return p;
}
async function read(client, table, fields, where) {
  let r;
  try {
    r = await client.call('RFC_READ_TABLE', {
      QUERY_TABLE: table, DELIMITER: '\u0001', FIELDS: fields.map((f) => ({ FIELDNAME: f })), OPTIONS: where.map((t) => ({ TEXT: t })),
    });
  } catch (e) {
    throw new Error(`RFC_READ_TABLE ${table} failed: ${e.key ?? e.message}`);
  }
  return r.DATA.map((d) => {
    const v = d.WA.split('\u0001'); const o = {};
    r.FIELDS.forEach((f, i) => { o[f.FIELDNAME] = (v[i] ?? '').trim(); });
    return o;
  });
}
const quote = (v) => `'${String(v).replace(/'/g, "''")}'`;

// ---------------------------------------------------------------- manifest
async function fetchSapEntries() {
  const url = `${REGISTRY}/package/${PACKAGE}?version=${VERSION}`;
  let res;
  try { res = await fetch(url); } catch (e) { console.error(`Cannot reach the registry (${url}): ${e.message}`); process.exit(2); }
  if (!res.ok) { console.error(`Registry answered ${res.status} ${res.statusText} for ${url}`); process.exit(2); }
  const body = await res.json();
  if (!body.manifest) { console.error(`No manifest in the registry answer for ${PACKAGE}@${VERSION}`); process.exit(2); }
  return { version: body.manifest.version, sapEntries: body.manifest.sapEntries ?? {} };
}

// Every row of one table, as found (true) or not (false) on the system. Rows with the same
// fields are read together: all but the last field fixed, the last one in an IN list
// (RFC_READ_TABLE option lines are at most 72 characters, one value per line).
async function checkTable(client, table, rows) {
  const result = new Map(); // JSON row -> boolean
  const groups = new Map();
  for (const row of rows) {
    const fields = Object.keys(row);
    const last = fields[fields.length - 1];
    const fixed = fields.slice(0, -1);
    const key = JSON.stringify([fields, fixed.map((f) => row[f])]);
    if (!groups.has(key)) groups.set(key, { fields, fixed, last, row, values: [] });
    groups.get(key).values.push(row[last]);
    result.set(JSON.stringify(row), false);
  }
  for (const g of groups.values()) {
    const values = [...new Set(g.values)];
    for (let i = 0; i < values.length; i += 40) {
      const chunk = values.slice(i, i + 40);
      const where = g.fixed.map((f) => `${f} = ${quote(g.row[f])} AND`);
      where.push(`${g.last} IN (`);
      chunk.forEach((v, j) => where.push(`${quote(v)}${j < chunk.length - 1 ? ',' : ''}`));
      where.push(')');
      for (const found of await read(client, table, g.fields, where)) {
        const row = Object.fromEntries(g.fields.map((f) => [f, found[f]]));
        const id = JSON.stringify(row);
        if (result.has(id)) result.set(id, true);
      }
    }
  }
  return result;
}

// ---------------------------------------------------------------- main
loadEnv();
const { version, sapEntries } = await fetchSapEntries();

const client = new Client(connParams(PREFIX), { timeout: 60 });
try { await client.open(); } catch (e) { console.error(`Cannot log on to the ${PREFIX}* system: ${e.message ?? JSON.stringify(e)}`); process.exit(2); }
const si = (await client.call('RFC_SYSTEM_INFO', {})).RFCSI_EXPORT;
const cv = await read(client, 'CVERS', ['COMPONENT', 'RELEASE', 'EXTRELEASE'], ["COMPONENT = 'SAP_BASIS'"]);
const label = `${si.RFCSYSID} (SAP_BASIS ${cv[0]?.RELEASE} SP ${cv[0]?.EXTRELEASE})`;
console.log(`Package:          ${PACKAGE}@${version} (${VERSION})`);
console.log(`Backwards system: ${label}`);

const missing = [];
let total = 0;
for (const [table, rows] of Object.entries(sapEntries)) {
  if (!rows?.length) continue;
  let result;
  try { result = await checkTable(client, table, rows); } catch (e) { console.error(e.message); await client.close(); process.exit(2); }
  let tableMissing = 0;
  for (const [id, found] of result) {
    total++;
    const desc = Object.entries(JSON.parse(id)).map(([k, v]) => `${k} = ${v}`).join(', ');
    if (!found) { tableMissing++; missing.push(`${table}: ${desc}`); } else if (VERBOSE) console.log(`  OK      ${table}: ${desc}`);
  }
  console.log(`  ${table.padEnd(10)} ${String(result.size).padStart(5)} entries, ${tableMissing} missing`);
}
await client.close();

if (missing.length) {
  console.log(`\nMISSING on ${label} (${missing.length}):`);
  for (const m of missing.sort()) console.log(`  ${m}`);
  console.log(`\n${PACKAGE}@${version} does not install on ${label}: ${missing.length} of ${total} SAP entries are missing.`);
  process.exit(1);
}
console.log(`\nAll ${total} SAP entries of ${PACKAGE}@${version} exist on ${label}.`);
