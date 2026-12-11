// test-corpus/ts-calls/b.ts — calls the imported `verdict` from a function
// and from a method.
import { verdict } from './a.js';

export function wrap(x: number): number {
  return verdict(x);
}

export class K {
  run(x: number): number {
    return verdict(x + 1);
  }
}
