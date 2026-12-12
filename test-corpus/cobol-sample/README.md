# cobol-sample

Fixture of `cobol-language-support`, written for Graphos (no third-party code).

| Item | Expected |
|---|---|
| Source format | `main.cob`, `util.cob`, both copybooks: free; `legacy.cbl`: fixed |
| Programs | `main.cob`: `Main`, `Main-Callback` (nested in `Main`); `util.cob`: `Util-Run`, `Util-Helper`; `legacy.cbl`: `LEGACY` |
| `COPY` (`imports`) | `main.cob` → `copybooks/DD-SAMPLE.cpy`, `main.cob` → `copybooks/ASSERT.cpy`, `legacy.cbl` → `copybooks/DD-SAMPLE.cpy` |
| `CALL` (`calls`) | `Main` → `Util-Run`, `Main` → `Util-Helper`, `Util-Run` → `Util-Helper`, `LEGACY` → `Util-Run` |
| `ENTRY` (`references`) | `Main` → `Main-Callback` |
| Not edges | `CALL CALLBACK-PTR` (dynamic), `CALL "CBL_OPEN_FILE"` (external), the `CALL` in a comment and in a string |
| Sections and paragraphs (`fine`) | `main.cob`: paragraph `MAIN-LOOP` in `Main`; `legacy.cbl`: section `MAIN-SECTION`, paragraph `MAIN-PARA` in `LEGACY`. Not labels: `GOBACK.`, `STOP RUN.`, the `DISPLAY LK-VALUE` / `GOBACK.` lines |
| Long line | the second `CALL "Util-Helper"` of `main.cob` runs past column 72 |
