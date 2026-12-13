"""Location profiles at fixed Tukey shapes and scale. Requires NumPy, SciPy, Matplotlib."""
import os
from pathlib import Path

for variable in ('OPENBLAS_NUM_THREADS', 'OMP_NUM_THREADS', 'MKL_NUM_THREADS'):
    os.environ[variable] = '1'

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import numpy as np
from scipy.optimize import brentq


def profile(u, shape):
    # Inward distances above the lower endpoint, at true mu=0, sigma=1.
    def depth(p):
        return (p**shape - np.expm1(shape*np.log1p(-p)))/shape
    width = 2/shape
    y = depth(u)
    left, right = y.min(), width-y.max()
    span = left + right

    def evaluate(fraction, derivative=False):
        # Fraction 0 is upper-end contact. Fraction 1 is lower-end contact.
        a = (y-y.min()) + (1-fraction)*span
        b = (y.max()-y) + fraction*span
        if shape in (1, 2):
            return -len(y)*np.log(width)
        if shape < 1 and fraction in (0, 1):
            return -np.inf
        near = np.minimum(a, b)
        p = np.array([brentq(lambda r: depth(r)-d, 0, .5, xtol=1e-21)
                      if 0 < d < width/2 else (0 if d == 0 else .5) for d in near])
        denom = p**(shape-1) + (1-p)**(shape-1)
        if derivative:
            g = (shape-1)*(p**(shape-2)-(1-p)**(shape-2))/denom**2
            return span*np.sum(np.where(a<b, g, -g))
        return -np.log(denom).sum()

    fractions = np.linspace(0, 1, 401)
    if shape < 1:
        tail = np.geomspace(1e-10,.002,65)
        fractions = np.sort(np.r_[fractions,tail,1-tail])
    values = np.array([evaluate(f) for f in fractions])
    if shape < 1:
        peak = brentq(lambda r: evaluate(r, True), 1e-6, 1-1e-6)
    elif shape in (1, 2):
        peak = None
    else:
        peak = float(values[-1] > values[0])
        if shape == 2.5:
            # Strict log concavity on the closed support for 2 < shape <= 8/3.
            if evaluate(0,True) <= 0:
                peak = 0.
            elif evaluate(1,True) >= 0:
                peak = 1.
            else:
                peak = brentq(lambda f: evaluate(f, True), 0, 1)
    best = evaluate(peak if peak is not None else .5)
    assert np.max(values) <= best + 1e-10
    return fractions, values-best, peak, right/span


def main():
    n = 48
    u = np.random.default_rng(20261213).uniform(size=n)
    ink, muted = '#142b40', '#445c70'
    fig, axes = plt.subplots(2, 3, figsize=(12.3, 7.5))
    fig.subplots_adjust(top=.776, bottom=.17, left=.068, right=.965, hspace=.74, wspace=.29)
    fig.text(.032,.925,'How the Tukey shape changes the location fit',
             size=22, color=ink, weight='bold')
    fig.text(.032,.862,'Log likelihood relative to its maximum   /   48 observations, known scale and shape',
             size=12.5, color=muted)
    cases = [(0.5, 'Critical'),(.75, 'Fractional'),(1, 'Uniform'),(1.25, 'U-shaped'),
             (1.5, 'U-shaped'),(2.5, 'Centre-peaked')]
    for ax, (shape, name) in zip(axes.flat, cases):
        x, y, peak, truth = profile(u, shape)
        print(shape, peak, truth, y[0], y[-1])
        color = '#00796e' if shape < 1 else ('#6351a2' if shape == 1 else '#af4e17')
        label = '1 or 2' if shape == 1 else f'{shape:g}'
        bottom = -5 if shape < 1 else (-1 if shape == 1 else min(-.01,1.11*y.min()))
        ax.set_title(f'λ = {label}   ·   {name}', fontsize=12, color=ink, loc='left', pad=10, weight='bold')
        ax.set_xlim(-.02,1.02)
        ax.set_ylim(bottom,-.12*bottom)
        ax.set_xticks([0,.5,1],['Left','Midpoint','Right'])
        ax.axvline(truth,ls=(0,(3,3)),c='#8796a1',lw=1.4)
        ax.grid(axis='y',color='#d7e1e5',linewidth=.8)
        ax.plot(x[1:-1] if shape<1 else x, y[1:-1] if shape<1 else y,
                lw=2.8,c=color)
        if peak is not None:
            ax.scatter([peak],[0],s=70,color=color,edgecolor='white',linewidth=1.2,clip_on=False,zorder=4)
        else:
            ax.text(.5,-.53,'Every location ties',ha='center',color=color,
                    weight='bold',bbox=dict(facecolor='white',edgecolor='none',pad=2))
        ax.tick_params(labelsize=9.5,colors=muted,length=0,pad=5)
        for side in ('top','right','left'):
            ax.spines[side].set_visible(False)
        ax.spines['bottom'].set_color('#beced7')
    fig.text(.032,.075,'Each panel spans the feasible location interval. The dashed line marks truth and the dot marks the best fit.',
             fontsize=11.5, color=ink)
    fig.text(.032,.032,'Same quantile draws in every panel. Vertical scales vary. Below shape one the log likelihood falls to −∞ at both ends.',
             fontsize=10.5,color=muted)
    fig.savefig(Path(__file__).with_suffix('.png'), dpi=140)


if __name__=='__main__':
    main()
