# trm-server: agent instructions

All project instructions live in AGENTS.md, imported below. The rule that matters most:
**every ABAP change must import on SAP_BASIS 700 SP12.** That includes unit tests, and
it holds for every task, not only compatibility work. Write 7.00 ABAP from the start and
run `npm run lint` (abaplint v700 + `scripts/check-abap700.mjs`) before you finish.

@AGENTS.md
