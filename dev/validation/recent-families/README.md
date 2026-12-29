# Ten-family regression and evidence audit

For [#151](https://github.com/JonasMoss/univariateML/issues/151),
the [initial review](../../research/evaluations/2026-12-29-family-coverage.md)
records which evidence existed at its baseline. The
[current check](../../tools/recent_families.py) reads the dossiers,
graded atlas, written supplement and frozen samples directly.

Run from the repository root with Python and PyYAML.

~~~sh
just recent-families
python3 dev/tools/test_recent_families.py
just board --check
~~~

The first command checks 102 free subsets. It joins both inventories
by family and exact hold set, checks the complementary free set,
requires the applicable written study, compares the numbered PGW claims
to their text and matches explicit no-MLE rules. The unit tests change
records in memory to verify the diagnostics. The board command also
validates the source evidence and dossier proof references. This is
a check of the record, without independent mathematical proof review.

## Running the same cases through both bindings

Build the targets you need using `just regen` for R and `just js-build`
for WebAssembly. The R adapter uses pkgload and jsonlite. The Node
adapter accepts a built ES module exporting a default Emscripten
factory. It must include all ten families. Run one or both adapters.

~~~sh
just recent-families --r
just recent-families --wasm build/js/univariateML.mjs
just recent-families --r --wasm build/js/univariateML.mjs
~~~

The adapters exercise the 102 fits plus ten fully specified laws and
17 targeted examples. The shared cases use the frozen estimates as
feasible held values. They distinguish divergent likelihoods from
unattained finite suprema, limiting distributions and estimates.
The targeted cases include a uniform plateau, critical scale collapse,
both PGW faces, GH and VG extreme spikes, an interior tilt with known
mean, the skew t threshold,
a progression of frequencies, the Ferguson endpoint and a pole.

For estimates we check exact holds within each runtime, names, density
sum and a likelihood floor at the feasible frozen point allowing
$10^{-7}$ per observation. For the selected limit examples we check
model, certification and finite parameters. The joint command also
compares certification and uniqueness across runtimes, preserving the
distinction between unknown uniqueness and multiple maxima. It checks
likelihoods and limit coefficients using
relative tolerance $10^{-9}$ and absolute tolerance $10^{-10}$.
Independent numerical evidence comes from `just quality` and the
scripts linked in the research studies. Agreement of bindings using
a shared C++ core cannot rule out a common numerical defect.

### Generalized hyperbolic tilt

Add `--gh-tilt` to either binding check or the combined command
to include 432 independent mean equations for
[#155](https://github.com/JonasMoss/univariateML/issues/155).
The optional grid requires mpmath.

~~~sh
just recent-families --gh-tilt --r --wasm build/js/univariateML.mjs
~~~

For $r=\beta/\alpha$, $a=\alpha\delta$, $t=\sqrt{1-r^2}$ and
zero location, compute the scaled mean
$(ra/t)K_{\lambda+1}(at)/K_\lambda(at)$ at 48 decimal digits.
Divide by $\alpha$ and repeat the observation three times. The
[tilt equation](../../research/evaluations/2026-12-29-gh-geometry.md#tilt-alone)
then gives the desired coefficient $\alpha r$ up to input rounding.
The grid crosses twelve orders, four signed ratios including
$1-2^{-24}$, three products and three choices of $\alpha$. Each
fit must be a certified singleton. This check covers representable
interior roots. The binding tests separately check the numerical
failure for a root too close to the excluded boundary.
