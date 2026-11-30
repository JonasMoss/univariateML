import numpy as np, matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Polygon
from scipy import stats, special, integrate

C = dict(interior="#2a78d6", apex="#eb6834", side="#1baf7a", top="#6250d6", corner="#e34948")
INK, INK2, MUTED, SURF = "#0b0b0b", "#52514e", "#8a8984", "#fcfcfb"
plt.rcParams.update({"font.size": 10, "text.color": INK, "axes.edgecolor": MUTED})

def nig_from_triangle(chi, xi):
    rho = chi / xi; zeta = 1 / xi**2 - 1
    a = zeta / np.sqrt(1 - rho**2); return stats.norminvgauss(a, rho * a)

def std_grid(dist, n=400):
    med = dist.median(); iqr = dist.ppf(.75) - dist.ppf(.25)
    z = np.linspace(-4, 4, n); return z, dist.pdf(med + z * iqr) * iqr

def skewcauchy(c, sign=1):
    f = lambda x: c * special.k1e(c*np.sqrt(1+x*x)) * np.exp(-c*np.sqrt(1+x*x) + c*sign*x) / (np.pi*np.sqrt(1+x*x))
    Z = integrate.quad(f, -np.inf, np.inf, limit=400)[0]
    xs = np.linspace(-60, 400, 200001) if sign > 0 else np.linspace(-400, 60, 200001)
    cdf = np.cumsum(f(xs)) * (xs[1]-xs[0]) / Z
    q = lambda p: np.interp(p, cdf, xs)
    med, iqr = q(.5), q(.75) - q(.25)
    z = np.linspace(-4, 4, 400); return z, f(med + z*iqr) * iqr / Z

fig = plt.figure(figsize=(13, 7.6), facecolor=SURF)
ax = fig.add_axes([0.01, 0.05, 0.60, 0.90]); ax.set_facecolor(SURF)
ax.set_xlim(-1.45, 1.45); ax.set_ylim(-0.30, 1.30); ax.axis("off")

ax.add_patch(Polygon([[0,0],[1,1],[-1,1]], closed=True, fc=C["interior"], alpha=.10, ec="none"))
ax.plot([0,1],[0,1], color=C["side"], lw=3, solid_capstyle="round")
ax.plot([0,-1],[0,1], color=C["side"], lw=3, solid_capstyle="round")
ax.plot([-1,1],[1,1], color=C["top"], lw=3, solid_capstyle="round")
for s in (-1, 1): ax.plot(s, 1, "o", ms=11, color=C["corner"], mec=SURF, mew=2, zorder=5)
ax.plot(0, 0, "o", ms=11, color=C["apex"], mec=SURF, mew=2, zorder=5)
# axes hints
ax.annotate("", xy=(0.55, -0.14), xytext=(-0.55, -0.14), arrowprops=dict(arrowstyle="->", color=MUTED))
ax.text(0, -0.18, r"$\chi=\xi\,\beta/\alpha$  (skewness)", ha="center", va="top", color=INK2)
ax.annotate("", xy=(-1.30, 0.9), xytext=(-1.30, 0.1), arrowprops=dict(arrowstyle="->", color=MUTED))
ax.text(-1.33, 0.5, r"$\xi=(1+\delta\gamma)^{-1/2}$  (tail weight)", rotation=90, ha="right", va="center", color=INK2)

def inset(x, y, z, d, color, w=0.40, h=0.15, ref=None):
    ia = ax.inset_axes([x - w/2, y - h/2, w, h], transform=ax.transData)
    if ref is not None: ia.plot(ref[0], ref[1], color=MUTED, lw=1, ls=(0,(2,2)))
    ia.fill_between(z, d, color=color, alpha=.18, lw=0); ia.plot(z, d, color=color, lw=1.6)
    ia.set_xlim(-4, 4); ia.set_ylim(0, max(d.max(), ref[1].max() if ref is not None else 0)*1.08); ia.axis("off")

zn = np.linspace(-4, 4, 400); nref = (zn, stats.norm.pdf(zn*1.349)*1.349)   # normal at IQR scale
for chi, xi in [(0, .40), (.27, .58), (-.27, .58), (0, .78), (.52, .80)]:
    z, d = std_grid(nig_from_triangle(chi, xi)); inset(chi, xi, z, d, C["interior"], ref=nref)
    ax.plot(chi, xi, ".", color=C["interior"], ms=4)
# side edges: shifted IG at xi=.5
for s in (-1, 1):
    zeta = 1/.5**2 - 1; ig = stats.invgauss(1/zeta)
    z, d = std_grid(ig); d = d if s > 0 else d[::-1]
    inset(s*.78, .42, z, d, C["side"], ref=nref)
# apex and top edge
inset(-0.30, 0.02, zn, nref[1], C["apex"])
zc = np.linspace(-4, 4, 400); inset(0, 1.10, zc, stats.cauchy.pdf(zc), C["top"], ref=nref)
for s in (-1, 1):
    z, d = skewcauchy(1.0, s); inset(s*1.12, 1.10, z, d, C["corner"], w=.36, ref=nref)

ax.text(0, 1.30, "NIG shape triangle: limit models at the faces", ha="center", va="top",
        fontsize=13, weight="bold")
ax.text(0.45, 0.02, "insets: density on median/IQR scale;\ndashed = normal for comparison",
        fontsize=8.5, color=INK2, va="bottom", ha="left")

# legend / regime table on the right
lx = fig.add_axes([0.63, 0.06, 0.36, 0.86]); lx.axis("off"); lx.set_xlim(0, 1); lx.set_ylim(0, 1)
rows = [
 ("interior", "Interior  ($|\\chi|<\\xi<1$)", "NIG",
  "regular, DQM, nonsingular info\n$\\sqrt{n}$, LAN, efficient MLE\nnot uniform: info in $\\xi$ $\\sim\\xi^2$ near apex"),
 ("apex", "Apex  $(0,0)$", "normal",
  "cusp; cone $\\mathbf{R}^3\\times[0,\\infty)$\n$\\chi$ at $\\sqrt{n}$, $\\xi$ at $n^{-1/4}$\nLR $\\to\\frac{1}{2}\\chi^2_1+\\frac{1}{2}\\chi^2_2$;  ~½ escape to side edge"),
 ("side", "Side edges  $|\\chi|=\\xi$", "shifted inverse Gaussian",
  "one-sided regular boundary\n$\\sqrt{n}$, LR $\\to\\frac{1}{2}\\chi^2_0+\\frac{1}{2}\\chi^2_1$\nescape target is a threshold model"),
 ("top", "Top edge  $\\xi=1$", "Cauchy (whole edge = one model)",
  "KL$(\\mathrm{Cauchy}\\,||\\,\\mathrm{NIG})=\\infty$, Hellinger$^2\\sim a$\nshape rate $n$; $\\beta$-score has infinite variance\nextreme-value-type limit"),
 ("corner", "Corners  $(\\pm1,1)$", "GH skew-Cauchy family",
  "blow-up: limit depends on direction\none tail $x^{-3/2}$, other exponential\nCauchy $\\to$ Lévy along the corner"),
]
y = .97
for key, title, model, body in rows:
    lx.plot([.02], [y-.012], "o" if key in ("apex","corner") else "s", ms=10, color=C[key], mec=SURF)
    lx.text(.07, y, title, weight="bold", va="top", fontsize=10.5)
    lx.text(.07, y-.04, "limit model: " + model, va="top", fontsize=9.5, color=INK2, style="italic")
    lx.text(.07, y-.075, body, va="top", fontsize=9.5, color=INK, linespacing=1.35)
    y -= .195
fig.text(.99, .015, "Pointwise asymptotics when the truth sits at each location. Derivation sketches, unchecked.",
         ha="right", fontsize=8.5, color=MUTED)
fig.savefig(str(__import__("pathlib").Path(__file__).with_name("nig-geometry.png")), dpi=150, facecolor=SURF)
