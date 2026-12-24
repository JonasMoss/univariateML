# Where the conclusions fail

The examples use the notation of [the main theorem](theory.md).

## 1. A consistent strict local maximum can have the wrong limit

This modifies the moving triangle in the supplied moving-spike research notes. The new peak is low enough to preserve continuous information and high enough in slope to create a score root.

Use Lebesgue measure on $(0,1)$, $|t|\le 1/4$, $\psi(z)=(1-z^2)_+^2$, $c=\int\psi=16/15$. Put
$$
b_t(x)=t^4\psi((x-t)/t^6)\quad(t>0),\qquad b_t=0\quad(t\le0),
\qquad
p_t(x)=\frac{1+t(2x-1)+b_t(x)}{1+c(t_+)^{10}}.
$$
The true parameter is zero. These positive semialgebraic densities are normalized since the bump lies strictly inside the interval. For every fixed observation the parameter section is continuously differentiable, including at zero. The model is identifiable on the upper half of the interval by the ratio of the two affine coefficients.

**Regularity.** On a set of length $2t^6$ the bump derivative in $t$ is $O(t^{-2})$, zero elsewhere. Its squared integral is $O(t^2)$. Since $p_t$ tends uniformly to one and is bounded below, $\partial_t\sqrt{p_t}$ converges in $L^2$ to $(2x-1)/2$. Away from zero ordinary bounded domination applies locally. Hence information is continuous with $I(0)=1/3$. Directly the supremal square-root remainder is $O(\delta^2)$ pointwise uniformly in $x$. Thus (U) holds even without invoking the theorem. A global MLE exists by compactness and is consistent by the bounded continuous compact uniform law and strict KL separation. Its limit is $N(0,3)$ on the root-n scale.

**The spurious peak.** Under uniform sampling put $m=X_{(1)}$. On $t=m+m^6u$, $|u|\le1/4$, only the minimum can hit the bump with probability tending to one. Indeed $nm$ is tight and the probability of any pair within $4(K/n)^6$ is $O(K^6n^{-4})$ for fixed $K$. On this event write $A_t(x)=1+t(2x-1)$. The log likelihood equals
$$
B(t)+\log(1+b_t(m)/A_t(m)),\qquad
B(t)=\sum_i\log A_t(X_i)-n\log(1+ct^{10}).
$$
The first two derivatives of $B$ are bounded by $Cn$. Subtract $B(m)$ and divide by $m^4$. The background term tends to zero in $C^2([-1/4,1/4])$ in probability, with norm $O_P(nm^2)$. The other term tends in $C^2$ to $\psi(-u)$, since
$$
b_t(m)/m^4=(1+m^5u)^4\psi(-u/(1+m^5u)^6).
$$
The $C^2$ statement is only on the displayed interval, separated from the joins of the bump. The limit has strictly negative second derivative on this interval and opposite derivative signs at the ends. Thus there is a unique interior strict local maximum there with probability tending to one. Select the smallest maximizer on this random interval when it lies in the parameter domain and has an interior unique maximizer, falling back to a global fit otherwise. These are measurable by continuous compact maximization after rescaling to a fixed interval. Consequently
$$
n\tilde t_n\Rightarrow\operatorname{Exp}(1),\qquad \sqrt n\tilde t_n\to_P0.
$$
This selection is consistent at the specified truth. It can be made consistent at all fixed truths by using it only if the global fit has absolute value below $n^{-1/4}$ and otherwise using the global fit. Even the local peak is then selected with probability tending to one at zero. Its gain over zero is $o_P(1)$ by uniform LAN. Twice its loss relative to the global fit tends to $\chi^2_1$. This last fact distinguishes a local maximum from an $o_P(1)$ near-maximizer of the total log likelihood.

## 2. Observation dimension, versions and uniformity

**A two-dimensional observation.** There is a semialgebraic counterexample in observation dimension two and parameter dimension two. Use the uniform probability measure on $(-1,1)^2$. For $\|h\|<1/4$ let $r=\|h\|$, $\phi(z)=(1-\|z\|^2)_+^2$, and set
$$
w_h(x)=1+h^Tx+\phi((x-h)/r^2),\qquad q_h=w_h/\|w_h\|_2.
$$
Omit the bump at zero. These are positive continuous-in-parameter sections for every fixed $x$, including $x=0$. The bump stays inside the square. Its integral and squared integral are constants times $r^4$, and its first moment is its integral times $h$. Thus the squared normalizer is $1+r^2/3+O(r^4)$ and semialgebraic by the same exact integration. The bump has norm $O(r^2)$, so DQM holds at zero with derivative $h^Tx$ and information $4I_2/3$. Away from zero the bump is $C^1$ in parameters with gradient $O(r^{-2})$ supported on area $O(r^4)$, giving DQM there and uniformly bounded information after normalization. But at $h=x$ the bump equals one. For all small $\delta$, the supremal remainder is at least $1/2$ throughout $0<\|x\|\le\delta$, and its squared integral is at least $\pi\delta^2/16$. Thus (U) fails.

**Density versions.** On $(0,1)$ with Lebesgue measure take $p_h(x)=1+h(2x-1)+\mathbf1_{\{x=h\}}$ near $h=0$. Its laws are smooth and information locally bounded. The extra value changes the supremum on $(0,\delta)$ by order one. Continuity just at the truth for each fixed $x$ is insufficient.

## 3. Two more failed weakenings

**Merely bounded ordinary score energy cannot replace the energy upper limit when deriving DQM.** On $(0,1)$ use the positive kernel $w_t(x)=1+t(2x-1)+(1-x/t^2)_+^2$, omitting the last term at zero. Normalize in $L^2$. Each observation has a smooth neighborhood of zero. The bump derivative is $O(1/|t|)$ on an interval of length $t^2$, giving bounded ordinary energy. Its squared norm before differentiation is $t^2/5$. The normalizer is $1+O(t^2)$ by direct integration. Pointwise differentiation forces the proposed derivative $2x-1$, yet the remainder divided by $|t|$ has norm tending to $1/\sqrt5$. DQM fails. This does not challenge the result assuming DQM separately.

**Continuous information still fails to rescue two observation dimensions.** Strengthen the earlier example on the uniform probability square $(-1,1)^2$. Write $r=|h|$, $d=|x-h|$, $L=\log(1/r^2)$ for $0<r<1/4$. Use
$$
b_h(x)=\begin{cases}1&d\le r^4,\\
\log(r^2/d)/L&r^4<d<r^2,\\0&d\ge r^2,
\end{cases}\qquad w_h=1+h^Tx+b_h,\quad b_0=0.
$$
Normalize in $L^2$. These functions are definable in the real exponential field. The normalizer is definable too, since the radial integrals for the first two bump moments reduce to integrals of $s(\log s)^j$ with $j=0,1,2$ and the centered first spatial moment vanishes. Each observation has a smooth neighborhood of zero. The bump norm is $O(r^2)$, proving DQM at zero. Away from zero the pieces match continuously and have locally bounded slopes, so DQM holds by domination. On the annulus the gradient norm is bounded by $1/(Ld)+4/(rL)$. Polar integration gives
$$
\int |\nabla_h b_h|^2d\mu=O(1/L+r^2/L^2)\to0.
$$
The two boundary circles are null at fixed $h$. Thus the normalized square-root derivative converges strongly in $L^2$ at zero and information is continuous there with value $4I_2/3$. Yet at $h=x$ the bump is one. For small $\delta$ the squared envelope integral is at least $\pi\delta^2/16$. The observation dimension obstruction persists even for $L^2$ continuously differentiable models.

Splitting alternate binary digits of a uniform scalar into two independent uniforms and rescaling to the square pulls this example back to one real observation. All integral estimates and parameter continuity survive. This measurable encoding loses definability and shows why an ordered, tame family matters.


## 4. DQM alone does not control the envelope

Here is the high moving spike from the original research notes. On $(0,1)$ take
$$
p_t(x)=\frac{1+t(2x-1)+b_t(x)}{1+(t_+)^{15}},
\qquad b_t(x)=t^{-1}(1-|x-t|/t^{16})_+\quad (t>0)
$$
and set $b_t=0$ for $t\le0$, with $|t|<1/4$. Its mass is $t^{15}$. For each fixed observation the section is continuous and the bump disappears near zero. The squared Hellinger distance to the affine density is at most their $L^1$ distance $2(t_+)^{15}$. Thus DQM holds at zero, with score $2x-1$. At any fixed nonzero parameter the square-root sections are locally uniformly Lipschitz with a.e. derivatives, giving DQM by domination. Yet at $t=x$ the squared remainder is bounded below by $c/x$ for sufficiently small positive $x$. Its envelope integral is infinite at every positive small radius. The pairwise Lipschitz assumption must fail by Section 2 of the theorem. This is different from Section 1, where lowering the bump preserved the envelope and left a spurious stationary point.
