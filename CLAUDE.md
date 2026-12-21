# forg

## Code style

- No comments in code: no `//`, `///`, `(* *)`, `/* */` in F# and C#, and no `#` in forg source.
  Make the code explain itself through names, small functions and types instead.
  Explanations that are needed belong in `docs/SPEC.md` or in the commit message.
- Exceptions:
  - `// arrange`, `// act` and `// assert` to mark the parts of a test.
  - `# target: <target>` on the first line of a file in `tests/errors/`: the test runner reads it.
