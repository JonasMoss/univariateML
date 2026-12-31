"""Extract the truth tests' density calls for standalone C++ probes."""
import re


def density_adapters(distributions):
    calls = {}
    for golden in sorted(distributions.glob('*/golden.json')):
        folder = golden.parent
        text = (folder/'test.cpp').read_text()
        before, _, args = text.partition(f'mltest::check_dpqr_truth("{folder.name}",')
        density = re.match(r'\s*\[\]\(([^\n]*?)\)\s*\{\s*return ([^;]+);\s*\}', args)
        if not density:
            raise ValueError(f'{folder.name}: missing density adapter in check_dpqr_truth')
        signature, call = density.groups()
        names = [re.search(r'(\w+)\s*$', arg)[1] for arg in signature.split(',')]
        mapping = dict(zip(names, ('x', 'p', 'log'), strict=True))
        # A namespace alias in the test block is out of scope in the probe.
        for alias in re.findall(r'\bnamespace\s+(\w+)\s*=\s*cppunivariate::distributions\s*;', before):
            if call.startswith(alias + '::'):
                call = 'cppunivariate::distributions' + call[len(alias):]
                break
        calls[folder.name] = re.sub(r'\b\w+\b', lambda m: mapping.get(m[0], m[0]), call)
    return calls
