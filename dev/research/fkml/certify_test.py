"""End-to-end checks of the reusable proof, including failure paths."""
import tempfile
from random import Random

from certify import certify, compile_worker, estimate
from shape_cover import S, edge_example, example


with tempfile.TemporaryDirectory() as tmp:
    exe = compile_worker(tmp)

    def run(x, budget=100000):
        stage, nodes, result = certify(x, 1e-10, budget, lambda: exe)
        print(stage, nodes, result, flush=True)
        return stage, result

    x = [v/S for v in edge_example()]
    assert run(x, 1) == ('budget', None)
    stage, fit = run(x)
    assert stage == 'unique' and fit[2] == 1
    assert abs(fit[3]-.5021935451242) < 1e-10
    bounds = list(zip(fit[4::2], fit[5::2]))
    assert estimate(bounds, True, False, x, 1e-18) is None
    x = [v/S for v in example()]
    stage, fit = run(x)
    assert stage == 'unique' and fit[4] <= 0 <= fit[5]
    assert abs(fit[1]-1.0040144999766) < 1e-10
    assert abs(fit[2]-.5032504331104) < 1e-10
    assert abs(fit[3]-fit[2]) < 1e-10
    rng = Random(114)
    x = [5 + 3*v/S + rng.uniform(-1e-8, 1e-8) for v in example(18001)]
    rng.shuffle(x)
    stage, fit = run(x)
    assert stage == 'unique' and abs(fit[0]-5) < 1e-6 and fit[2] != fit[3]
