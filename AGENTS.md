# MANDATORY: every line of ABAP must run on SAP_BASIS 700 SP12

**This applies to every change, in every file, for every task**: new features, bug fixes,
refactors, unit tests, test classes, reports, function modules, the installer. It is
never "only for the compatibility campaign" or "only for old-release work". trm-server
ships one code line, and the oldest supported target is **SAP_BASIS 700 SP12**. A commit
that does not import there is broken, even if it activates on S/4 and abaplint is green.

This keeps happening: new commits, test classes in particular, use modern syntax
(`DURATION SHORT`, `RISK LEVEL HARMLESS`, `cl_abap_unit_assert`, `&&`, a method call
inside a call) and break the 700 import (e.g. `Unable to interpret 'DURATION'` in
`/ATRM/CL_ACTION_OUTPUT========CCAU`). Before you write ABAP:

1. Write **7.00 ABAP from the start**. Do not write modern ABAP and plan to downport it.
   The section below lists every rule. Where they disagree with your habits or with
   "what SAP recommends today", **the rules below win**.
2. Copy conventions from existing 700-clean code in this repo, e.g.
   `src/#atrm#cl_action_log_reader.clas.testclasses.abap` for test classes. Never copy
   from S/4 examples or SAP documentation for newer releases.
3. Before calling the work done, run **`npm run lint`**. It runs abaplint (`v700`) **and**
   `scripts/check-abap700.mjs`, which catches the 7.00 breakers abaplint misses. Both
   must report 0 issues. For source you write into SAP through ARC-1, save it to a scratch
   `.abap` file first and run `node scripts/check-abap700.mjs <file>`.
4. A green check is necessary, not sufficient. Also read the changed objects against the
   rules below, the whole class: the import log shows only the first error per program.
5. Never waive a checker finding (`" abap700-ok`) just to make it pass. Use the waiver only
   for a proven false positive, with the reason on the line.
6. When a 700 import log reveals a new kind of failure, add the rule below **and** a check
   to `scripts/check-abap700.mjs`, so it cannot come back.

CI (`.github/workflows/abap700-check.yml`) runs the same `npm run lint` on every push,
including abapGit pushes from SAP.

# Old-release compatibility (SAP_BASIS 700 / 702)

"Review the code and apply the AGENTS.md rules" means: go through this object by object,
not just run `npm run lint`.

Do not treat a zero-issue abaplint result as an ECC import simulation. The dependency
bundle is not the target system's exact DDIC/API catalog, and abaplint currently does not
reliably catch all of these SAP_BASIS 700 differences:

- a type, class, interface, method or function module that exists in the lint dependency
  set or on S/4 but not on the real ECC system;
- `ORDER BY PRIMARY KEY` applied to an object that is a database view on the target;
- old-kernel method-call grammar differences, especially section keywords inside a
  functional call;
- generated function-group/include syntax and other errors that only appear during the
  target system's import generation phase.
- Never use release-specific system aliases such as `SYST_BATCH`, `SYST_SUBRC`,
  `SYST_MSGID`, `SYST_MSGNO`, `SYST_MSGTY` or `SYST_MSGV`. Type saved system values with
  the corresponding fields: `TYPE sy-batch`, `sy-subrc`, `sy-msgid`, `sy-msgno`,
  `sy-msgty`, and `sy-msgv1` through `sy-msgv4`.
- Do not use `ORDER BY PRIMARY KEY` for a query that can address a view. When only one
  matching row is required, use `SELECT SINGLE`. Otherwise name the ordering fields
  explicitly. Before transport, search the complete source set for `ORDER BY PRIMARY
  KEY`; the compatibility sweep intentionally leaves none in `/ATRM/CL_TRANSPORT`.
- In a functional method call, do not write section keywords inside the parentheses.
  For a returning call, use `result = class=>method( parameter = value )`, without
  `EXPORTING`. For calls needing `IMPORTING`, `RECEIVING`, `CHANGING` or `EXCEPTIONS`,
  use classic `CALL METHOD` syntax.
- On code paths that showed old-parser ambiguity for a static classic call, use the
  fully dynamic form, for example `CALL METHOD ('/ATRM/CL_ABAPGIT')=>('SERIALIZE') ...`.
  This is also the required pattern when the class or method may not exist on an older
  release.
- Avoid static references to optional platform APIs. Known examples from this campaign
  include `CL_ABAP_PSE`, `/UI2/CL_JSON`, newer package APIs, RAP/workbench APIs and LXE
  translation types/classes. Resolve them dynamically and catch `CX_ROOT` so absence
  degrades cleanly.
- **A fallback is not enough: optional objects must not be named in the statement.**
  `CALL FUNCTION 'X'` and `AUTHORITY-CHECK OBJECT 'X'` make `X` a required SAP entry when
  the package is published, so the install aborts where `X` is missing, even if the code
  catches that at runtime. Pass the name through a variable (`CALL FUNCTION lv_funcname`,
  `AUTHORITY-CHECK OBJECT lv_objct`). Found so far: `TR_REQ_CHECK_KEY_STR`,
  `SBUF_RESET_BUFFERED_TABLE`, `S_TABU_NAM`. Add new ones to `MISSING_LITERALS` in
  `scripts/check-abap700.mjs`. `npm run test-backwards` checks the published entries.
- Do not depend on standard type `SYMSG`/`SYMSG_TAB` being present. The project-owned
  `/ATRM/SYMSG` structure and `/ATRM/SYMSG_TAB` table type are the portable contract.
- **No `&&` string operator.** Use `CONCATENATE ... INTO ...`, with `SEPARATED BY space`
  where a blank is wanted. Operands must be character-like, so move an integer into a
  `string` variable first (`code_text = code.`). abaplint does **not** flag `&&` even with
  `syntax.version` `v700`.
- **No string templates (`|...{ }...|`).** abaplint `v700` does flag these.
- **No 7.02 built-in string/predicate functions**: `replace( )`, `condense( )`,
  `to_upper( )`, `to_lower( )`, `substring*( )`, `shift_left/right( )`, `boolc( )`,
  `concat_lines_of( )`, `escape( )`, `matches( )`, `contains*( )`, `line_exists( )`,
  `line_index( )`, `cmax/cmin/nmax/nmin( )`, etc. Use the classic statements
  (`REPLACE [FIRST|ALL] OCCURRENCES OF [REGEX] ... IN ... WITH ...`, `CONDENSE`,
  `TRANSLATE ... TO UPPER CASE`, `READ TABLE ... TRANSPORTING NO FIELDS`). The 7.0 parser
  reports an unknown function as a broken method call ("The syntax for a method
  specification is objref->method or class=>method"). `strlen( )`, `xstrlen( )` and
  `lines( )` are fine.
- **No calculation expressions as operands of control statements.** `CASE bits DIV 16.`
  fails ("." expected after "BITS"). Compute into a variable first, then use it in
  `CASE`, `WHEN`, `IF`, `ELSEIF`, `WHILE` or `CHECK`. Plain assignments
  (`x = ( a - 2 ) * 8.`) and functional method calls in `IF` are fine. The same applies to
  other operand positions: `READ TABLE ... INDEX lv_index - 1.` fails ("Unable to
  interpret '-'"); compute `lv_position = lv_index - 1.` first.
- **No method call as an operand of `APPEND`/`INSERT`.** `APPEND cl=>get( ... ) TO tab.`
  fails ("Field 'GET(' is unknown"). Assign the result to a variable, then append it.
- **No method call as an actual parameter of another call.** `meth( p = other( ) )`,
  `cl_aunit_assert=>assert_equals( act = lo_x->reason( ) ... )` and
  `set_msg_vars_for_clike( lo_root->get_text( ) )` all fail on 7.00. Call the inner method
  into a variable first. No method chaining either (`a->b( )->c( )`).
- **Declare every type group you use.** 7.00 does not load type groups implicitly: a
  class, program or function group that uses `abap_true`/`abap_bool`/`abap_parmbind_tab`
  needs `TYPE-POOLS abap.` (in a class: first statement of `PUBLIC SECTION`; in a
  function group: the TOP include). The same goes for `trwbo` (`TRWBO_REQUEST`, ...),
  `slis`, `icon`. Some type-group types do not exist on 7.00 at all, e.g. `STMS_FLAG`,
  `STMS_TP_IMPORT(S)`, `STMS_TP_FORWARDS`, `STMS_TP_MAINTAINS`, `STMS_TR_REQUESTS`. Use a
  project-owned type (`/atrm/cl_transport=>ty_tp_result`, `FLAG`) or create the data
  dynamically by absolute name (`CREATE DATA lr TYPE ('\TYPE-POOL=SEOP\TYPE=...')` inside
  `TRY ... CATCH cx_sy_create_data_error`). To bind a function-module parameter whose type
  differs by release, use `/atrm/cl_transport=>create_fm_param_data` (it reads the type from
  FUPARAREF).
- **DDIC types missing on 7.00 must be dynamic too**, not only classes. Examples found:
  `WBOBJTYPE`, `CLS_ATTRIBUTE`, `CLS_ATTRIBUTE_NAME`, `CLS_LINKED_OBJECTS`,
  `PAK_OBJECT_KEY`, `SEOP_METHODS_W_INCLUDE`, `SYSUUID_C32`, `DECFLOAT34`. Use
  `CREATE DATA ... TYPE ('NAME')` + `ASSIGN COMPONENT`, or `SELECT ... FROM (lv_table)`.
- **Classes missing on 7.00:** `CL_ABAP_CODEPAGE` (use
  `/atrm/cl_object=>utf8_to_string`, which wraps `CL_ABAP_CONV_IN_CE`),
  `CL_ABAP_UNIT_ASSERT` (use `CL_AUNIT_ASSERT`, always with named parameters;
  its `assert_subrc` has no default for `act`, so pass `act = sy-subrc`), `CL_SYSTEM_UUID`
  static methods (use FM `GUID_CREATE`).
- **Test classes:** no `RISK LEVEL`/`DURATION` additions. Write
  `CLASS ltc DEFINITION FOR TESTING` followed by the pseudo-comments
  `"#AU Risk_Level Harmless` and `"#AU Duration Short` on their own lines, then `.`.
  Asserts go through `CL_AUNIT_ASSERT` (never `CL_ABAP_UNIT_ASSERT`), with named
  parameters (`assert_initial( act = x )`). It has no `assert_table_contains`: use
  `READ TABLE ... TRANSPORTING NO FIELDS` + `assert_subrc( act = sy-subrc exp = 0 )`.
  Never pass a method call, `lines( )`, `strlen( )` or an offset/length access as `act`/`exp`:
  compute into a local variable first (`lv_lines = lines( lt_x ).`). Template:

  ```abap
  CLASS ltc_example DEFINITION FINAL FOR TESTING
    "#AU Risk_Level Harmless
    "#AU Duration Short
  .
    PRIVATE SECTION.
      METHODS does_x FOR TESTING.
  ENDCLASS.

  CLASS ltc_example IMPLEMENTATION.
    METHOD does_x.
      DATA lv_act TYPE i.
      lv_act = /atrm/cl_x=>calc( 2 ).
      cl_aunit_assert=>assert_equals( act = lv_act exp = 4 ).
    ENDMETHOD.
  ENDCLASS.
  ```
- **No functional method call inside an arithmetic expression** in new code
  (`x = sy-datum + get_days( ).`). Assign the call to a variable, then compute.
- **The import log shows only the first error per program**, and in a class pool the local
  test classes (CCAU) are compiled before the method includes (CM*). A fixed CCAU error
  can reveal errors in methods in the next import round: sweep the whole class.
- **A method cannot have `RETURNING` together with `EXPORTING` or `CHANGING`.** Make the
  result an `EXPORTING` parameter and call it with classic
  `CALL METHOD ... EXPORTING ... IMPORTING ...`.
- **No pragmas (`##...`).** Use pseudo-comments (`"#EC ...`) instead. abaplint `v700`
  flags these.
- `/ATRM/CX_EXCEPTION` has **no own constructor**: it inherits the one of
  `CX_STATIC_CHECK`. `message` and `if_t100_message~t100key` are filled from `sy` in
  `raise`, the only place that creates the exception (the class is `CREATE PROTECTED`).
  Do not add a hand-written constructor back. ADT re-inserts `##ADT_SUPPRESS_GENERATION`
  into any constructor that differs from the generated one, even if you remove it from the
  source, and that pragma breaks the 7.00 import. The unit test
  `ltc_exception->message_from_sy` guards the message behavior.
- `CONCATENATE ... IN BYTE MODE` needs byte-like operands: use `x` variables
  (`DATA byte_80 TYPE x LENGTH 1 VALUE '80'.`), not character literals.

# Writing a post activity

Scope: `src/post_activity/`, the `/ATRM/CL_PA_*` family. Read this before adding or
changing a post activity class.

The runtime contract (constant `TRM_PA`, static `PRE`/`EXECUTE`, elementary IMPORTING
parameters, `MESSAGES TYPE /atrm/symsg_tab`, `&LANDSCAPE_TRANSPORT&`, no dialogs, safe to
repeat, raise `/ATRM/CX_EXCEPTION` on failure) is documented in the class documentation of
`/ATRM/CL_POST_ACTIVITY` (`#atrm#cl_post_activity.clas.xml`). Follow it. That
documentation is generic: **never list or describe the shipped post activities in it.**

Every `/ATRM/CL_PA_*` class must also follow the same presentation template, so that all
post activities look alike in the CLI and in the value help:

1. **Class description** (`DESCRIPT`, max 60 characters): a short imperative phrase that
   says what the activity does, e.g. `Activate SICF node`, `Publish OData V4 service
   group`, `Regenerate SAP_ALL profile`. TRM logs it in the CLI while the activity runs, so
   it must be readable at a glance. No "TRM post activity:" prefix, no trailing period, and
   never truncated.
2. **ABAP Doc class header**, right before `CLASS ... DEFINITION`, with these five
   paragraphs in this order, each one a `"! <p>` ... `"! </p>` block:
   - `Post activity:` what it does and why it is needed after an install.
   - `Parameters:` every manifest parameter in upper case, `(mandatory)` or `(optional)`,
     its meaning, its default when empty, and `&LANDSCAPE_TRANSPORT&` where it applies.
     `Parameters: none.` when there are none.
   - `PRE:` when it asks for execution, and when it raises with manual steps.
     `PRE: none, EXECUTE always runs.` when there is no `PRE`.
   - `EXECUTE:` how the work is done: API or reports called, what is recorded in the
     transport.
   - `Notes:` what is called dynamically, which client/system the change reaches, what
     happens on a release without the API.

   Escape `>` as `&gt;` in ABAP Doc (`CL_ICF_TREE=&gt;ACTIVATE_NODE`).
3. **Method ABAP Doc** for `PRE` and `EXECUTE`: a one-line summary first, then
   `@parameter` for **every** parameter and `@raising` for the exception. Use the same
   wording for the shared parameters:

   ```abap
   "! @parameter messages           | Messages for the install log
   "! @parameter execute            | X when EXECUTE must run
   "! @raising   /atrm/cx_exception | Raised when <what fails>
   ```

   Manifest parameters get a short, concrete description (TRM clients show it in the value
   help), with an example or the default where it helps.

Reference: `/atrm/cl_pa_activate_sicf_node` (with `PRE`) and `/atrm/cl_pa_sap_all_regen`
(no parameters, no `PRE`). Like every other ABAP change, a post activity must import on
SAP_BASIS 700 SP12 and pass `npm run lint`.

# Writing an object dependency handler

Scope: `src/objs/`, the `/ATRM/CL_OBJECT_*` family. Read this before adding or changing
a dependency handler for an object type.

## Golden rule: `src/` is read-only from here

`src/` is the abapGit push/commit mirror of this repository, nothing in it is authored
locally. Every change described in this document is made **in the SAP system** through
ARC-1. Never hand-edit or hand-create files under `src/`.

## How a handler gets picked: `/atrm/cl_object_dispacher`

`/atrm/cl_object_dispacher=>get( key )` builds a class name dynamically —
`'/ATRM/CL_OBJECT_' && key-object` (uppercased, `key-object` being the TADIR object
type, e.g. `DOMA`, `DEVC`, `MSAG`) — and tries `CREATE OBJECT ro_instance TYPE
(lv_class_name)`. If that class doesn't exist (`CATCH cx_dynamic_check`), it falls back
to the default `/atrm/cl_object`. A BAdI can still swap the instance afterwards, but
that's out of scope here.

Consequence: a handler for object type `XYZG` **must** be named exactly
`/ATRM/CL_OBJECT_XYZG`, `PUBLIC`, `CREATE PUBLIC`, `INHERITING FROM /atrm/cl_object`.
Nothing else needs to reference it — the dispatcher finds it purely by name, and if the
object type doesn't exist in a given system release the dynamic `CREATE OBJECT` simply
falls through to the default, no error.

Note also: `/atrm/cl_object_dispacher=>get_package_dependencies` runs one `SORT ...
BY tabname tabkey. DELETE ADJACENT DUPLICATES ... COMPARING tabname tabkey.` on every
object's result *after* `get_dependencies` returns. Duplicate entries inside a single
handler are harmless — the dispatcher cleans them up. Don't add dedup logic for its own
sake.

## The contract: `/atrm/if_object~get_dependencies`

```
METHODS get_dependencies EXPORTING dependencies TYPE /atrm/object_dependency_t.
```

Each row of `/atrm/object_dependency_t` is `TABNAME` + `TABKEY` (the identity of the
dependency) plus `DEVCLASS` / `TRM_PACKAGE_NAME` / `TRM_PACKAGE_REGISTRY` (where that
dependency resolves to, if it's part of an installed TRM package).

The default implementation, in `/atrm/cl_object`, calls `REPOSITORY_ENVIRONMENT_ALL` for
the object's key and maps every `SENVI` row through `/atrm/cl_senvi_map=>get(...)` /
`map_dependencies`. This is the "repository environment" mentioned throughout this doc —
SAP's generic where-used/environment API. It's good enough for some object types, only
partially maps others, and is flat-out useless for a few (it returns nothing meaningful,
or nothing at all).

## Building a dependency row — never construct one by hand

`/atrm/cl_object` exposes protected class-methods that are the *only* sanctioned way to
produce a `/atrm/object_dependency` row:

- `get_tadir_dependency( object, obj_name )` — resolves a TADIR entry (`R3TR <object>
  <obj_name>`) to its devclass / TRM package.
- `get_tfdir_dependency( funcname )` — same, for a function module (via TFDIR/V_FDIR ->
  its function group's TADIR entry).
- `get_cds_dependency( entity )` / `get_entity_dependency( entity )` — CDS/DDIC entity
  resolution built on top of the two above.
- Loop helpers that call the above per row and append the result:
  `append_table_dependencies`, `append_typed_dependencies`, `append_senvi_table_deps`,
  `append_composite_deps`, `append_lrep_dependencies`, `append_sdok_class_deps`. Prefer
  one of these over a hand-rolled `SELECT` + `LOOP` when the shape fits.

**Never populate `TABNAME`/`TABKEY`/`DEVCLASS`/`TRM_PACKAGE_*` yourself and `APPEND` that
struct.** Always get the row from `get_tadir_dependency`/`get_tfdir_dependency` (directly,
or via one of the `append_*` helpers) and append *that*. This is what "never append to
the dependencies table" means in practice — appending the struct these methods hand back
is fine and is exactly what every existing handler does (`/atrm/cl_object_devc`,
`/atrm/cl_object_doma`, `/atrm/cl_object_srvb`, ...); hand-building the struct is not.
These methods also transparently pick up dependencies the dispatcher already resolved
earlier in the same package scan (see the `LOOP AT /atrm/cl_object_dispacher=>dependencies`
at the top of `get_tadir_dependency`), which a manual `SELECT` against TADIR would miss.

`/atrm/cl_object` can in principle grow more such accessor methods later if a new case
needs one — for now, stick to what exists.

## Three handler shapes

Pick one per object type. Look at what `REPOSITORY_ENVIRONMENT_ALL` actually returns for
a sample object of that type before deciding.

### 1. Mixed — call `super`, then fill the gaps

Use when the repository environment gets *some* dependencies right but misses others.
Call super first, then append what it missed, checking for duplicates only if you want to
avoid redundant lookups (the dispatcher will dedup regardless).

Reference: `/atrm/cl_object_doma` — super handles the generic environment, the handler
additionally resolves the domain's conversion-exit function group/module, which
`REPOSITORY_ENVIRONMENT_ALL` doesn't surface.

```abap
CLASS /atrm/cl_object_xxxx DEFINITION
  PUBLIC
  INHERITING FROM /atrm/cl_object
  CREATE PUBLIC .

  PUBLIC SECTION.
    METHODS /atrm/if_object~get_dependencies REDEFINITION.
  PROTECTED SECTION.
  PRIVATE SECTION.
ENDCLASS.

CLASS /atrm/cl_object_xxxx IMPLEMENTATION.

  METHOD /atrm/if_object~get_dependencies.
    DATA: ls_dependency TYPE /atrm/object_dependency.

    super->/atrm/if_object~get_dependencies(
      IMPORTING dependencies = dependencies
    ).

    " ... resolve whatever super misses, via get_tadir_dependency / get_tfdir_dependency,
    " each lookup wrapped in its own TRY/CATCH cx_root ...
  ENDMETHOD.

ENDCLASS.
```

### 2. Custom only — skip `super`

Use when the repository environment is useless for this object type (empty, or noise).
Don't call `super`; resolve everything yourself from the object type's own DDIC tables.

Reference: `/atrm/cl_object_devc` — packages resolve their dependencies from `TDEVC`
(parent/main/enhanced package, component, default interface, switch id), `PERMISSION`
and `SFW_PACKAGE`, none of which `REPOSITORY_ENVIRONMENT_ALL` covers usefully for `DEVC`.
Note it still reads `TDEVC` fields dynamically via `ASSIGN COMPONENT` (see "write
dynamically" below) because not every field (e.g. `ENHANCED_PACKAGE`) exists on every
release, even though `TDEVC` itself always does.

### 3. Empty — the object type cannot have dependencies

Use when the object type is a leaf by design (nothing it could meaningfully depend on).
Redefine the method and leave it empty — don't call `super` (it would just add noise/cost
for no benefit).

Reference: `/atrm/cl_object_msag`:

```abap
METHOD /atrm/if_object~get_dependencies.
  " object cannot have dependencies
ENDMETHOD.
```

## Write dynamically outside of the `/atrm/cl_object` super call

This codebase ships into many different SAP releases. An object type's handler is only
ever instantiated when that object type actually exists there (see the dispatcher
fallback above) — but the ABAP *inside* the handler still has to activate and lint clean
everywhere, including on releases where some DDIC table, class, interface or function
module the handler touches doesn't exist at all. A static reference to something absent
is a hard syntax/activation error, not something a `TRY/CATCH` can save you from — so it
must never be written statically in the first place.

Rule of thumb: anything outside the `super->...get_dependencies(...)` call that isn't one
of the always-present base tables (`TADIR`, `TFDIR`/`V_FDIR`, `TDEVC`, `PERMISSION`,
`SFW_PACKAGE`, ...) or `/atrm/cl_object`'s own methods must be reached dynamically, and
the surrounding logic wrapped in `TRY ... CATCH cx_root` so a missing piece degrades to
"no extra dependency found" instead of blowing up the whole package scan.

Concrete patterns, all already used in this folder — reuse them rather than inventing new
ones:

| Need | Static (avoid for optional objects) | Dynamic (use instead) |
|---|---|---|
| Read an optional DDIC table/structure | `DATA ls_row TYPE ddldependency.` | `CREATE DATA lr_row TYPE ('DDLDEPENDENCY'). ASSIGN lr_row->* TO <ls_row>.` |
| Select from it | `SELECT * FROM ddldependency ...` | `SELECT * FROM (lv_table) INTO TABLE <lt_rows> WHERE (lv_where).` |
| Read a field that may not exist on every release | `ls_tdevc-enhanced_package` | `ASSIGN COMPONENT 'ENHANCED_PACKAGE' OF STRUCTURE ls_tdevc TO <fs>. CHECK sy-subrc = 0.` |
| Call a class/API that may not exist | `cl_wb_object_operator=>create_instance( ... )` | `CALL METHOD ('CL_WB_OBJECT_OPERATOR')=>('CREATE_INSTANCE') ... RECEIVING result = lo_operator.` |
| Call a method whose defining interface may not exist | `lo_operator->if_wb_object_operator~read( ... )` | `CALL METHOD lo_operator->('IF_WB_OBJECT_OPERATOR~READ') ... .` |
| Instantiate an optional class | `CREATE OBJECT lo_x TYPE cl_optional_thing.` | `CREATE OBJECT lo_x TYPE ('CL_OPTIONAL_THING').` |

See `/atrm/cl_object_srvb` for the fullest example: fully dynamic class/method
resolution, a dynamically-typed data reference for the result payload, and dynamic
`ASSIGN COMPONENT` to drill into it — the whole thing in one `TRY ... CATCH cx_root`
block, so on a release without RAP service bindings the class still activates and simply
returns no dependencies. `/atrm/cl_object_devc` is the milder version of the same idea:
`TDEVC` itself is safe to reference statically (it's ancient/universal), but its
newer/optional fields are still read through `ASSIGN COMPONENT`.

Per-lookup `TRY ... CATCH cx_root.` (with a one-line comment on *why* it can fail) around
each individual `get_tadir_dependency`/`get_tfdir_dependency` call is the existing
convention — it isolates one missing dependency from the rest of the handler's results.

## abaplint

`abaplint.json` pins `syntax.version` to `v700`. Concretely, that means:

- No inline declarations (`DATA(x) = ...`, `NEW #( )`) — classic `DATA:`/`TYPES:` blocks
  and `CREATE OBJECT`/`CREATE DATA`, as in every existing handler.
- Fully-dynamic invocation (`CALL METHOD (class)=>(method)`, `CALL METHOD obj->(method)`)
  needs the old `CALL METHOD` syntax — functional call syntax (`obj->method( )`) can't
  express a dynamic method name, so don't try to "modernize" it.
- String templates (`|...|`) and `&&` are **not** fine: they don't exist on 7.0 (see
  "Rules learned from the 7.0 campaign"). Use `CONCATENATE`.

Before considering a handler done, run `SAPLint` on it, and `node scripts/check-abap700.mjs`
on a scratch copy of its source (see the MANDATORY section at the top). A static `TYPE` reference to a
DDIC object, or a static `CALL FUNCTION '...'`/method call naming something that doesn't
exist in the target system, will fail `check_ddic`/`unknown_types`/`check_syntax` — that
failure is the signal you needed the dynamic form from the table above instead.

## Checklist for a new handler

1. Find the object's TR type code (e.g. from `SAPSearch`/TADIR) — that's the `<XXXX>` in
   `/ATRM/CL_OBJECT_<XXXX>`.
2. Investigate what `REPOSITORY_ENVIRONMENT_ALL` actually returns for a real object of
   that type, and what DDIC tables/APIs hold the dependencies it misses (if any).
3. Pick a shape: mixed (call super) / custom-only (skip super) / empty (cannot depend on
   anything) — see above.
4. `SAPWrite` the class in SAP: `PUBLIC INHERITING FROM /atrm/cl_object CREATE PUBLIC`,
   redefining `/atrm/if_object~get_dependencies`. Resolve every dependency row through
   `get_tadir_dependency`/`get_tfdir_dependency` (or an `append_*` helper) — never by
   hand. Reach anything outside of always-present base tables/`/atrm/cl_object` methods
   dynamically, each optional lookup in its own `TRY ... CATCH cx_root`.
5. `SAPLint` it and run `node scripts/check-abap700.mjs` on its source; fix anything flagged.
6. `SAPActivate` it.
