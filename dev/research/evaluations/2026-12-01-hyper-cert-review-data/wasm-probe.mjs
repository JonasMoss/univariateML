import create from '../../../../build/js/univariateML.mjs';

const m = await create();
const cap = Number.MAX_SAFE_INTEGER;
const cases = [
  { x: [1], held: { m: 2 ** 52 + 1, k: 2 ** 52 } },
  { x: [0, 1], held: { k: cap } },
  { x: [cap - 3, cap - 2], held: { N: cap } },
  { x: [0, 2], held: {} },
  { x: [0, 16], held: {} },
];
const results = cases.map(({ x, held }) => ({
  x, held, result: m.fithyper(new Float64Array(x), held, {}),
}));
console.log(JSON.stringify(results, (_, value) =>
  typeof value === 'number' && !Number.isFinite(value) ? String(value) : value, 2));
