// test-corpus/ts-calls/a.ts — function-call-graph fixture.
// Expected call pairs (see tests/Graphos/UseCase/CallGraphSpec.hs):
//   verdict -> helper   (same file)
//   wrap    -> verdict  (b.ts, imported)
//   K.run   -> verdict  (b.ts, imported, from a method)
export function helper(x: number): number {
  return x * 2;
}

export function verdict(x: number): number {
  return helper(x) + 42;
}
