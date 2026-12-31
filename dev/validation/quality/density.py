"""Shared declarative density reader (no distribution registry)."""
import importlib.util
import re
import sympy as sp


def density_expression(folder, meta, domains, prefer_spec=True):
    params = meta['params']
    id = folder.name
    syms = []
    source = meta['log_density']
    for p, (lo, hi) in zip(params, domains):
        assumptions = {'real': True}
        if lo >= 0:
            assumptions['positive' if lo > 0 or p['domain'][0] == '(' else 'nonnegative'] = True
        if p.get('integer'):
            assumptions['integer'] = True
        syms.append(sp.Symbol('p_' + p['name'], **assumptions))
    for p in sorted(params, key=lambda p: len(p['name']), reverse=True):
        source = re.sub('\\b' + p['name'] + '\\b', 'p_' + p['name'], source)
    x = sp.Symbol('x', real=True)
    local = {s.name: s for s in syms}
    local.update(x=x, k=sp.Symbol('k', integer=True, positive=True))
    if prefer_spec and (folder / 'spec.py').exists():
        spec = importlib.util.spec_from_file_location('quality_spec_' + id, folder / 'spec.py')
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        expr = module.log_density(dict(zip([p['name'] for p in params], syms)), x)
    else:
        expr = sp.sympify(source, locals=local)
    return syms, x, expr


class OrderK(sp.Function):
    """K_n(z) differentiated j times in n. SymPy only handles z."""
    def fdiff(self, argindex=1):
        n, z, j = self.args
        if argindex == 1:
            return OrderK(n, z, j+1)
        if argindex == 2:
            return -(OrderK(n-1, z, j) + OrderK(n+1, z, j))/2
        raise ValueError("Only the order and argument are differentiable")


def bessel_derivatives(expr):
    """Supply order derivatives and reuse the common normalizer over a sample."""
    from functools import lru_cache
    import mpmath as mp

    @lru_cache(maxsize=1024)
    def evaluate(n, z, j, precision):
        with mp.workprec(precision):
            if j == 0:
                return mp.besselk(n, z)
            return mp.diff(lambda v: mp.besselk(v, z), n, int(j))

    def order_k(n, z, j):
        return evaluate(n, z, j, mp.mp.prec)

    replacements = {k: OrderK(*k.args, 0) for k in expr.atoms(sp.besselk)
                    if k.args[0].free_symbols}
    return expr.xreplace(replacements), order_k
