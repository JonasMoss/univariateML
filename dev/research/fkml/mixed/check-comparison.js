// Numerical diagnostics for next-comparison.md (#114). Run with Node.
'use strict'

function bisect(f, hi) {
  let lo = 0
  if (!(f(hi) > 0)) throw Error('Missing upper bracket')
  for (let i = 0; i < 80; i++) {
    const mid = (hi + lo) / 2
    if (f(mid) > 0) hi = mid
    else lo = mid
  }
  return (hi + lo) / 2
}

function check() {
  const {log, exp, log1p, expm1, abs, max} = Math
  let cases = 0, error = 0, curvature = -Infinity
  for (const t of [.51, .8, .99])
  for (const r of [-1, -.2, 0, .49])
  for (const held of ['μ', 'σ', 't', 'r', 'none'])
  for (const g of [1e-35, 1e-12, 1e-4])
  for (const ratio of [-.9, 0, 1.5]) {
    const x = held === 't' ? 0 : .003
    const a = t + x, c = r + (held === 'r' ? 0 : .005)
    const rem = p => c === 0 ? -log1p(-p) : -expm1(c * log1p(-p)) / c

    function likelihood(m) {
      const y = held === 'μ' ? log1p(m) + log1p(x / t) : held === 'σ' ? 0 : -.002
      const v = a / t * exp(-y) * (g + m)
      const beta = 1 / a - 1, U = v ** (1 / a), V = v ** beta
      // Invert the original gap and the rescaled implicit equation separately.
      const p = bisect(p => p ** a + a * rem(p) - v, 2 * U)
      const W = bisect(w => w ** a + a * V * w * (rem(U * w) / (U * w)) - 1, 2)
      const direct = -y - log(p ** (a - 1) + (1 - p) ** (c - 1))
      const result = -y + beta * log(v) + (1 - a) * log(W)
        - log1p(V * W ** (1 - a) * (1 - U * W) ** (c - 1))
      error = max(error, abs(result - direct))
      return result
    }

    // The second difference estimates (g+m)^2 times the second m derivative.
    const m = ratio * g, step = .001 * (g + m)
    curvature = max(curvature,
      (likelihood(m + step) - 2 * likelihood(m) + likelihood(m - step)) * 1e6)
    cases++
  }
  if (!(cases === 540 && error < 1e-10 && curvature < 0)) {
    throw Error(JSON.stringify({cases, error, curvature}))
  }
  return {cases, error, curvature}
}

console.log(check())
