import json, sys
import numpy as np
r = json.load(open(sys.argv[1]))
print("Part A: 2-GMM, n=200 N(0,1)+shift; spike gain = spike - regular")
print(f"{'grid':>6} {'shift':>5} {'spike wins%':>11} {'med gain':>9} {'finest%':>8} {'extreme%':>8}")
for g in dict.fromkeys(q['grid'] for q in r['A']):
    for s in (0.0, 10.0):
        q = [a for a in r['A'] if a['grid'] == g and a['shift'] == s]
        gain = np.array([a['spike'] - a['regular'] for a in q])
        print(f"{g:>6} {s:5.0f} {100*np.mean(gain>0):11.0f} {np.median(gain):9.2f} {100*np.mean([a['finest'] for a in q]):8.0f} {100*np.mean([a['extreme'] for a in q]):8.0f}")
print("\nPart B: 3-parameter Weibull, n=200, loc=L; boundary (c<=1) vs regular local ML (c>=1)")
print(f"{'grid':>4} {'c':>4} {'L':>4} {'bdry wins%':>10} {'med c_bnd':>9} {'med c_smith':>11} {'med c_bnd-c_smith':>17} {'med c_reg':>9}")
for g in ("f8", "f4"):
    for c in (0.5, 1.5):
        for L in (0.0, 10.0):
            q = [b for b in r['B'] if b['grid'] == g and b['c_true'] == c and b['L'] == L]
            win = np.array([b['boundary'] > b['regular'] for b in q])
            cb = np.array([b['c_bnd'] for b in q]); cs = np.array([b['c_smith'] for b in q])
            print(f"{g:>4} {c:4.1f} {L:4.0f} {100*win.mean():10.0f} {np.median(cb):9.3f} {np.median(cs):11.3f} {np.median(cb-cs):17.3f} {np.median([b['c_reg'] for b in q]):9.3f}")
