module

public import Asymptotics.Families.GB2LocalDerivatives
public import UnivariateML.Family.Endpoint2GeneralizedBeta

set_option linter.style.header false

/-!
# One-sided curvature at a moving Pareto or beta endpoint

The variable y is the positive physical excess in the Pareto case,
and the positive log distance from the endpoint in the beta case.
In each case the lower power at y = 0 is held fixed. Uniform upper
bounds on the directional log Hessian retain a negative inverse-square
term in the endpoint direction even when it has infinite expectation.

## Deviations

These are single-observation bounds on affine lines in the specified
coordinates. They do not assert an information identity, integrability
of the bound under a particular law, or global localization.
-/

@[expose] public section

open Real Filter Topology Set

namespace Asymptotics.EndpointCurvature

noncomputable section

local notation "ψ" => TrGamma.psi

/-- First and second derivatives at a point, with first differentiability
on a neighborhood so the product and composition rules can be iterated. -/
structure Jet (f : ℝ → ℝ) (t d k : ℝ) : Prop where
  first : HasDerivAt f d t
  second : HasDerivAt (deriv f) k t
  near : ∀ᶠ x in 𝓝 t, DifferentiableAt ℝ f x

namespace Jet

variable {f g : ℝ → ℝ} {t d k e m : ℝ}

theorem affine (a b t : ℝ) : Jet (fun x ↦ a + b * x) t b 0 := by
  have hf (x : ℝ) : HasDerivAt (fun y ↦ a + b * y) b x := by
    simpa using ((hasDerivAt_id' x).const_mul b).const_add a
  exact ⟨hf t,(hasDerivAt_const t b).congr_of_eventuallyEq
    (Eventually.of_forall fun x ↦ (hf x).deriv),Eventually.of_forall fun x ↦
      (hf x).differentiableAt⟩

theorem const (a t : ℝ) : Jet (fun _ ↦ a) t 0 0 := by
  simpa using affine a 0 t

theorem add (hf : Jet f t d k) (hg : Jet g t e m) :
    Jet (fun x ↦ f x + g x) t (d + e) (k + m) := by
  refine ⟨hf.first.add hg.first,(hf.second.add hg.second).congr_of_eventuallyEq ?_,?_⟩
  · filter_upwards [hf.near,hg.near] with x h1 h2 using
      (h1.hasDerivAt.add h2.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with x h1 h2 using h1.add h2

theorem sub (hf : Jet f t d k) (hg : Jet g t e m) :
    Jet (fun x ↦ f x - g x) t (d - e) (k - m) := by
  refine ⟨hf.first.sub hg.first,(hf.second.sub hg.second).congr_of_eventuallyEq ?_,?_⟩
  · filter_upwards [hf.near,hg.near] with x h1 h2 using
      (h1.hasDerivAt.sub h2.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with x h1 h2 using h1.sub h2

theorem mul (hf : Jet f t d k) (hg : Jet g t e m) :
    Jet (fun x ↦ f x * g x) t (d * g t + f t * e) (k * g t + 2 * d * e + f t * m) := by
  refine ⟨hf.first.mul hg.first,?_,?_⟩
  · have H := (hf.second.mul hg.first).add (hf.first.mul hg.second)
    rw [hf.first.deriv,hg.first.deriv] at H
    apply (H.congr_deriv (by ring : _ = k * g t + 2 * d * e + f t * m)).congr_of_eventuallyEq
    filter_upwards [hf.near,hg.near] with x h1 h2 using
      (h1.hasDerivAt.mul h2.hasDerivAt).deriv
  · filter_upwards [hf.near,hg.near] with x h1 h2 using h1.mul h2

theorem cmul (hf : Jet f t d k) (a : ℝ) :
    Jet (fun x ↦ a * f x) t (a * d) (a * k) := by
  simpa using (const a t).mul hf

theorem comp (hg : Jet g (f t) e m) (hf : Jet f t d k) :
    Jet (fun x ↦ g (f x)) t (e * d) (m * d ^ 2 + e * k) := by
  have hev := hf.first.continuousAt.eventually hg.near
  refine ⟨hg.first.comp t hf.first,?_,?_⟩
  · have H := (hg.second.comp t hf.first).mul hf.second
    change HasDerivAt _ (m * d * deriv f t + deriv g (f t) * k) t at H
    rw [hf.first.deriv,hg.first.deriv] at H
    apply (H.congr_deriv (by ring : _ = m * d ^ 2 + e * k)).congr_of_eventuallyEq
    filter_upwards [hf.near,hev] with x h1 h2 using
      (h2.hasDerivAt.comp x h1.hasDerivAt).deriv
  · filter_upwards [hf.near,hev] with x h1 h2 using h2.comp x h1

theorem log (hf : Jet f t d k) (h : 0 < f t) :
    Jet (fun x ↦ Real.log (f x)) t (d / f t) (k / f t - (d / f t) ^ 2) := by
  have hev := hf.first.continuousAt.eventually (lt_mem_nhds h)
  refine ⟨hf.first.log h.ne',?_,?_⟩
  · have H := hf.second.div hf.first h.ne'
    rw [hf.first.deriv] at H
    apply (H.congr_deriv (by field_simp : _ = k / f t - (d / f t) ^ 2)).congr_of_eventuallyEq
    filter_upwards [hf.near,hev] with x h1 h2 using (h1.hasDerivAt.log h2.ne').deriv
  · filter_upwards [hf.near,hev] with x h1 h2 using h1.log h2.ne'

end Jet

def normal (a b : ℝ) := deriv ψ (a + b) - deriv ψ a

theorem betaNorm {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    Jet (fun x ↦ -UnivariateML.Beta.logBeta (x,b)) a (ψ (a + b) - ψ a) (normal a b) := by
  have hlog {x : ℝ} (hx : 0 < x) : HasDerivAt (Real.log ∘ Gamma) (ψ x) x := by
    have h := Real.hasDerivAt_Gamma_of_pos hx
    rw [TrGamma.psi,h.deriv]
    exact h.log (Gamma_pos_of_pos hx).ne'
  have hder {x : ℝ} (hx : 0 < x) :
      HasDerivAt (fun x ↦ -UnivariateML.Beta.logBeta (x,b)) (ψ (x+b) - ψ x) x := by
    have H := ((hlog (add_pos hx hb)).comp x ((hasDerivAt_id' x).add_const b)).sub
      ((hlog hx).add_const (Real.log (Gamma b)))
    rw [mul_one] at H
    apply H.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds hx] with y hy
    simp only [Pi.sub_apply,Function.comp_apply,BetaPrime.logBeta_eq hy hb]
    ring
  refine ⟨hder ha,?_,(lt_mem_nhds ha).mono fun x hx ↦ (hder hx).differentiableAt⟩
  have H := (((TrGamma.analyticAt_psi (add_pos ha hb)).differentiableAt.hasDerivAt).comp
    a ((hasDerivAt_id' a).add_const b)).sub (TrGamma.analyticAt_psi ha).differentiableAt.hasDerivAt
  rw [mul_one] at H
  apply H.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds ha] with y hy using (hder hy).deriv


theorem softplus (z : ℝ) :
    Jet (fun x ↦ log (1 + exp x)) z (sigmoid z) (sigmoid z * (1 - sigmoid z)) := by
  have h (x : ℝ) : HasDerivAt (fun y ↦ log (1 + exp y)) (sigmoid x) x := by
    apply (((Real.hasDerivAt_exp x).const_add 1).log (by positivity)).congr_deriv
    rw [sigmoid_def,exp_neg]; field_simp; ring
  exact ⟨h z,(hasDerivAt_sigmoid z).congr_of_eventuallyEq
    (Eventually.of_forall fun x ↦ (h x).deriv),Eventually.of_forall fun x ↦
      (h x).differentiableAt⟩

theorem logComplement {z : ℝ} (hz : 0 < z) :
    Jet (fun x ↦ log (1 - exp (-x))) z (1 / (exp z - 1))
      (-exp z / (exp z - 1) ^ 2) := by
  have h {x : ℝ} (hx : 0 < x) :
      HasDerivAt (fun y ↦ log (1 - exp (-y))) (1 / (exp x - 1)) x := by
    have he := exp_lt_one_iff.mpr (neg_neg_of_pos hx)
    have ht := sub_pos.mpr (one_lt_exp_iff.mpr hx)
    apply ((((hasDerivAt_id' x).neg.exp).const_sub 1).log
      (sub_pos.mpr he).ne').congr_deriv
    simp only [Pi.neg_apply,exp_neg]
    field_simp [ht.ne']
  refine ⟨h hz,?_,(lt_mem_nhds hz).mono fun x hx ↦ (h hx).differentiableAt⟩
  have H := (hasDerivAt_const z (1:ℝ)).div ((Real.hasDerivAt_exp z).sub_const 1)
    (sub_pos.mpr (one_lt_exp_iff.mpr hz)).ne'
  simp only [zero_mul,one_mul,zero_sub] at H
  apply H.congr_of_eventuallyEq
  filter_upwards [lt_mem_nhds hz] with y hy using (h hy).deriv

/-- The physical Pareto log kernel. The first argument is the power and
the second is the held lower beta shape. -/
def pareto (g p y s q : ℝ) :=
  log g + -UnivariateML.Beta.logBeta (q,p) - g * p * log s +
    (g * p - 1) * log y - (p + q) * log (1 + exp (g * (log y - log s)))

theorem pareto_eq {y s q g p : ℝ} (hp : 0 < p) (hq : 0 < q) :
    pareto g p y s q = GB2LogLaw.logDensity (log s) g p q (log y) - log y := by
  rw [pareto,GB2LogLaw.logDensity_eq,BetaPrime.logBeta_eq hq hp,BetaPrime.logBeta_eq hp hq,
    add_comm q p]
  ring

/-- u, v, w vary the excess, scale and upper shape respectively.
The reported threshold varies at rate -u. -/
def paretoH (g p y s q u v w : ℝ) :=
  let r := sigmoid (g * (log y - log s))
  let a := u / y
  let b := v / s
  normal q p * w ^ 2 + g * p * b ^ 2 - (g * p - 1) * a ^ 2 -
    ((p + q) * (r * (1 - r) * (g * (a - b)) ^ 2 + r * (g * (b ^ 2 - a ^ 2))) +
      2 * w * r * (g * (a - b)))

theorem pareto_jet {g p t u v w : ℝ} {Y S Q : ℝ → ℝ}
    (hY : Jet Y t u 0) (hS : Jet S t v 0) (hQ : Jet Q t w 0)
    (hy : 0 < Y t) (hs : 0 < S t) (hq : 0 < Q t) (hp : 0 < p) :
    ∃ d, Jet (fun x ↦ pareto g p (Y x) (S x) (Q x)) t d
      (paretoH g p (Y t) (S t) (Q t) u v w) := by
  have hys := ((hY.log hy).sub (hS.log hs)).cmul g
  have h := ((((Jet.const (log g) t).add ((betaNorm hq hp).comp hQ)).sub
    ((hS.log hs).cmul (g*p))).add ((hY.log hy).cmul (g*p-1))).sub
    (((Jet.const p t).add hQ).mul ((softplus _).comp hys))
  refine ⟨_,h.first,?_,h.near⟩
  apply h.second.congr_deriv
  unfold paretoH
  simp only [zero_div, zero_sub,add_zero,zero_add,mul_zero,zero_mul]
  ring

/-- The beta log density of the log distance y from the moving end.
The held shape is q. The opposite shape p and the power a can vary. -/
def beta (q y a p : ℝ) :=
  log a + -UnivariateML.Beta.logBeta (p,q) - p * a * y + (q - 1) * log (1 - exp (-(a*y)))

/-- On strictly feasible samples the physical generalized beta
log likelihood differs from the log-distance criterion only by a
data term, also when the upper endpoint b varies. -/
theorem beta_eq {n : ℕ} (x : Fin n → ℝ) {b : ℝ} (hb : 0 < b)
    (hx : ∀ i, x i ∈ Ioo 0 b) (a p q : ℝ) :
    UnivariateML.Endpoint2GeneralizedBeta.logLik x b p q a =
      (∑ i, beta q (log b - log (x i)) a p) - ∑ i, log (x i) := by
  rw [← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  have h : UnivariateML.Endpoint2GeneralizedBeta.unitData x b a i =
      exp (-(a * (log b - log (x i)))) := by
    rw [UnivariateML.Endpoint2GeneralizedBeta.unitData,
      Real.rpow_def_of_pos (div_pos (hx i).1 hb), log_div (hx i).1.ne' hb.ne']
    congr 1
    ring
  rw [h,log_exp,beta]
  ring

/-- Directions are in log endpoint, power and opposite shape order. -/
def betaH (q y a p u v w : ℝ) :=
  let z := exp (a * y)
  (-(v / a) ^ 2) + normal p q * w ^ 2 -
    (2 * w * v * y + 2 * (w * a + p * v) * u) +
      (q - 1) * (-z * ((a * u + y * v) / (z - 1)) ^ 2 + 2 * u * v / (z - 1))

theorem beta_jet {q t u v w : ℝ} {Y A P : ℝ → ℝ}
    (hY : Jet Y t u 0) (hA : Jet A t v 0) (hP : Jet P t w 0)
    (hy : 0 < Y t) (ha : 0 < A t) (hp : 0 < P t) (hq : 0 < q) :
    ∃ d, Jet (fun x ↦ beta q (Y x) (A x) (P x)) t d
      (betaH q (Y t) (A t) (P t) u v w) := by
  have h := (((hA.log ha).add ((betaNorm hp hq).comp hP)).sub ((hP.mul hA).mul hY)).add
    (((logComplement (mul_pos ha hy)).comp (f:=fun x ↦ A x * Y x) (hA.mul hY)).cmul (q-1))
  refine ⟨_,h.first,?_,h.near⟩
  apply h.second.congr_deriv
  unfold betaH
  simp only [zero_div, zero_sub,add_zero,zero_add,mul_zero,zero_mul]
  rw [div_pow (A t * u + Y t * v)]
  ring

/-- Spend part of a negative diagonal on an unrestricted mixed entry. -/
theorem complete {c : ℝ} (hc : 0 < c) (x b : ℝ) :
    2 * b * x ≤ c * x ^ 2 + b ^ 2 / c := by
  field_simp
  linarith only [sq_nonneg (c*x-b)]

private theorem unit_sq {x : ℝ} (hx : |x| ≤ 1) : x ^ 2 ≤ 1 := by
  simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg x) hx 2

private theorem unit_prod {x y : ℝ} (hx : |x| ≤ 1) (hy : |y| ≤ 1) :
    |x * y| ≤ 1 := by
  rw [abs_mul]
  exact (mul_le_of_le_one_left (abs_nonneg _) hx).trans hy

private theorem unit_div {v a l : ℝ} (hv : |v| ≤ 1) (hl : 0 < l) (ha : l ≤ a) :
    |v / a| ≤ 1 / l := by
  rw [abs_div,abs_of_pos (hl.trans_le ha)]
  exact div_le_div₀ zero_le_one hv hl ha

theorem normal_bound {l b : ℝ} (hl : 0 < l) (hb : 0 < b) (B : ℝ) :
    ∃ M : ℝ, ∀ a ∈ Icc l B, ∀ w : ℝ, |w| ≤ 1 → normal a b * w ^ 2 ≤ M := by
  have h : ContinuousOn (fun a ↦ normal a b) (Icc l B) := by
    intro a ha
    have hp := hl.trans_le ha.1
    have h1 := (TrGamma.analyticAt_psi (add_pos hp hb)).deriv.continuousAt
    have h2 := (TrGamma.analyticAt_psi hp).deriv.continuousAt
    exact ((h1.comp (f:=fun x ↦ x+b) (continuousAt_id.add_const b)).sub h2).continuousWithinAt
  obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn h
  refine ⟨M,fun a ha w hw ↦ ?_⟩
  have h' : |normal a b| ≤ M := by simpa [Real.norm_eq_abs] using hM a ha
  exact (mul_le_mul_of_nonneg_right (le_abs_self _) (sq_nonneg _)).trans
    ((mul_le_of_le_one_right (abs_nonneg _) (unit_sq hw)).trans h')

/-- The singular beta block has a bounded upper side even when the
power is free. Retain a fixed fraction of the negative pole. -/
theorem beta_block {a y : ℝ} (ha : 0 < a) (hy : 0 < y) (u v : ℝ) :
    -exp (a*y) * ((a*u + y*v) / (exp (a*y)-1)) ^ 2 + 2*u*v / (exp (a*y)-1) ≤
      5 * (v / a) ^ 2 + (a*u) ^ 2 / 4 - (u/y) ^ 2 / 8 := by
  let z := exp (a*y)
  let d := z-1
  let U := a*u/d
  let V := y*v/d
  let W := v/a
  have hz : 1 < z := one_lt_exp_iff.mpr (mul_pos ha hy)
  have hd : 0 < d := sub_pos.mpr hz
  have hlo : a*y ≤ d := by
    unfold d z
    linarith [add_one_le_exp (a*y)]
  have hhi : d ≤ a*y*z := by
    have h := add_one_le_exp (-(a*y))
    rw [exp_neg,← one_div,le_div_iff₀ (exp_pos _)] at h
    unfold d z
    linarith
  have hV : V ^ 2 ≤ W ^ 2 := by
    have hv : |V| ≤ |W| := by
      unfold V W
      rw [abs_div,abs_mul,abs_of_pos hy,abs_of_pos hd,abs_div,abs_of_pos ha]
      field_simp
      linarith only [mul_le_mul_of_nonneg_right hlo (abs_nonneg v)]
    simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg _) hv 2
  have hU : (u/y)^2 ≤ 2*U^2 + 2*(a*u)^2 := by
    have hu : |u/y| ≤ |U| + |a*u| := by
      unfold U
      rw [abs_div,abs_of_pos hy,abs_div,abs_of_pos hd,abs_mul,abs_of_pos ha]
      field_simp
      rw [show z = d + 1 by unfold d; ring] at hhi
      linarith only [mul_le_mul_of_nonneg_right hhi (abs_nonneg u)]
    have hsq := pow_le_pow_left₀ (abs_nonneg _) hu 2
    rw [sq_abs] at hsq
    refine hsq.trans ?_
    nlinarith only [sq_nonneg (|U| - |a*u|),sq_abs U,sq_abs (a*u)]
  change -z * ((a*u+y*v)/d)^2 + 2*u*v/d ≤ 5*W^2 + (a*u)^2/4 - (u/y)^2/8
  rw [add_div,show 2*u*v/d = 2*W*U by unfold W U; field_simp]
  change -z * (U+V)^2 + 2*W*U ≤ _
  linarith only [hU,hV,complete (by norm_num : (0:ℝ)<1/4) U W,
    mul_le_mul_of_nonneg_right hz.le (sq_nonneg (U+V)),sq_nonneg (U+2*V)]


/-- A linear upper envelope valid down to the beta edge and out to
infinity, uniformly on each positive nuisance box. The negative
correction also detects directions with a nonintegrable Hessian. -/
theorem beta_upper {l B q : ℝ} (hl : 0 < l) (hq : 1 < q) :
    ∃ C : ℝ, ∀ a ∈ Icc l B, ∀ p ∈ Icc l B, ∀ y > 0, ∀ u v w : ℝ,
      |u| ≤ 1 → |v| ≤ 1 → |w| ≤ 1 →
      betaH q y a p u v w ≤ C + 2 * y - (q - 1) / 8 * (u / y) ^ 2 := by
  obtain ⟨M,hM⟩ := normal_bound hl (by linarith : 0 < q) B
  refine ⟨M + 4 * B + (q - 1) * (5 * (1/l)^2 + B^2/4),?_⟩
  intro a ha p hp y hy u v w hu hv hw
  have ha0 := hl.trans_le ha.1
  have hp0 := hl.trans_le hp.1
  have h2 := neg_le_abs (w*v)
  have hy' := mul_le_mul_of_nonneg_right (h2.trans (unit_prod hw hv)) hy.le
  have h3 (c x : ℝ) (hc : 0 < c) (hc' : c ≤ B) (hx : |x| ≤ 1) :
      |c * x| ≤ B := by
    rw [abs_mul,abs_of_pos hc]
    exact (mul_le_of_le_one_right hc.le hx).trans hc'
  have hwu := neg_le_abs (a*(w*u))
  have hvu := neg_le_abs (p*(v*u))
  have h4 := hwu.trans (h3 a (w*u) ha0 ha.2 (unit_prod hw hu))
  have h5 := hvu.trans (h3 p (v*u) hp0 hp.2 (unit_prod hv hu))
  have h6 := pow_le_pow_left₀ (abs_nonneg _) (h3 a u ha0 ha.2 hu) 2
  have h7 := pow_le_pow_left₀ (abs_nonneg _) (unit_div hv hl ha.1) 2
  rw [sq_abs] at h6 h7
  have h8 := mul_le_mul_of_nonneg_left ((beta_block ha0 hy u v).trans
    (sub_le_sub (add_le_add (mul_le_mul_of_nonneg_left h7 (by norm_num : (0:ℝ)≤5))
      (div_le_div_of_nonneg_right h6 (by norm_num : (0:ℝ)≤4))) le_rfl)) (sub_nonneg.mpr hq.le)
  unfold betaH
  dsimp only
  linarith only [h8,h4,h5,hy',hM p hp w hw,sq_nonneg (v/a)]

theorem pareto_cutoff {l g p B : ℝ} (hl : 0 < l) (hg : 0 < g) (hp : 0 < p)
    (hB : 0 < B) (ha : 1 < g * p) :
    ∃ K : ℝ, ∀ s ≥ l, ∀ q ≤ B, ∀ y > 0,
      (p + q) * g * sigmoid (g * (log y - log s)) ≤ (g * p - 1) / 2 + K * y ^ 2 := by
  let m := (p + B)*g
  have hm : 0 < m := by unfold m; positivity
  have hev := tendsto_sigmoid_atBot.eventually
    (gt_mem_nhds (show 0 < (g*p-1)/2/m by exact div_pos (half_pos (sub_pos.mpr ha)) hm))
  obtain ⟨x,hx⟩ := hev.exists
  let R := exp (log l + x/g)
  have hR : 0 < R := exp_pos _
  refine ⟨m / R^2,?_⟩
  intro s hs q hq y hy
  let r := sigmoid (g * (log y - log s))
  have hr : 0 ≤ r := (sigmoid_pos _).le
  have h1 : (p + q) * g * r ≤ m * r := by
    exact mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_right (add_le_add le_rfl hq) hg.le) hr
  refine h1.trans ?_
  rcases le_total y R with h|h
  · have he := (log_le_log hy h)
    unfold R at he
    rw [log_exp] at he
    have hy' : g*(log y - log s) ≤ x := by
      rw [mul_comm,← le_div_iff₀ hg]
      linarith only [he,log_le_log hl hs]
    have hsig : r ≤ sigmoid x := by
      unfold r
      rw [sigmoid_def,sigmoid_def]
      exact inv_anti₀ (by positivity) (add_le_add le_rfl
        (exp_le_exp.mpr (neg_le_neg hy')))
    have hle := (le_div_iff₀ hm).mp (hsig.trans hx.le)
    rw [mul_comm r] at hle
    exact hle.trans (le_add_of_nonneg_right (by positivity))
  · have hle : m ≤ m / R^2 * y^2 := by
      have ht := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hR.le h 2)
        (show 0 ≤ m/R^2 by positivity)
      rwa [div_mul_cancel₀ _ (by positivity)] at ht
    exact (mul_le_of_le_one_right hm.le (sigmoid_lt_one _).le).trans
      (hle.trans (le_add_of_nonneg_left (half_pos (sub_pos.mpr ha)).le))


/-- A constant upper envelope for a moving Pareto threshold, scale and
upper shape, retaining a negative inverse-square term. The bound holds
even when both nuisance directions are present. -/
theorem pareto_upper {l B g p : ℝ} (hl : 0 < l) (hB : 0 < B) (hg : 0 < g)
    (hp : 0 < p) (ha : 1 < g * p) :
    ∃ C : ℝ, ∀ s ∈ Icc l B, ∀ q ∈ Icc l B, ∀ y > 0, ∀ u v w : ℝ,
      |u| ≤ 1 → |v| ≤ 1 → |w| ≤ 1 →
      paretoH g p y s q u v w ≤ C - (g * p - 1) / 4 * (u / y) ^ 2 := by
  obtain ⟨M,hM⟩ := normal_bound hl hp B
  obtain ⟨K,hK⟩ := pareto_cutoff hl hg hp hB ha
  let c := (g*p-1)/4
  have hc : 0 < c := by unfold c; linarith
  refine ⟨M + g*p*(1/l)^2 + |K| + g^2/c + 2*g*(1/l),?_⟩
  intro s hs q hq y hy u v w hu hv hw
  let r := sigmoid (g * (log y - log s))
  let A := u/y
  let b := v/s
  have hr : 0 < r := sigmoid_pos _
  have hr' : r ≤ 1 := (sigmoid_lt_one _).le
  have hpq : 0 < p+q := add_pos hp (hl.trans_le hq.1)
  have hh := mul_le_mul_of_nonneg_left (sq_nonneg (g*(A-b)))
    (mul_nonneg hpq.le (mul_nonneg hr.le (sub_nonneg.mpr hr')))
  have hb : |b| ≤ 1/l := unit_div hv hl hs.1
  have hb2 := pow_le_pow_left₀ (abs_nonneg _) hb 2
  rw [sq_abs] at hb2
  have h3 := mul_le_mul_of_nonneg_left hb2 (mul_pos hg hp).le
  have h4 := mul_nonneg (mul_pos (mul_pos hpq hr) hg).le (sq_nonneg b)
  have h5 : (p+q)*g*r*A^2 ≤ (g*p-1)/2*A^2 + |K| := by
    have h := mul_le_mul_of_nonneg_right (hK s hs.1 q hq.2 y hy) (sq_nonneg A)
    rw [add_mul _ (K*y^2), mul_assoc K,show y^2 * A^2 = u^2 by unfold A; field_simp] at h
    exact h.trans (add_le_add le_rfl ((mul_le_mul_of_nonneg_right (le_abs_self K)
      (sq_nonneg u)).trans (mul_le_of_le_one_right (abs_nonneg K) (unit_sq hu))))
  have h6 : |w*r*g| ≤ g := by
    rw [abs_mul, abs_of_pos hg]
    exact mul_le_of_le_one_left hg.le (unit_prod hw (by rwa [abs_of_pos hr]))
  have h7 := pow_le_pow_left₀ (abs_nonneg _) h6 2
  rw [sq_abs] at h7
  have h8 := complete hc A (-(w*r*g))
  rw [neg_sq] at h8
  have h9 := h8.trans (add_le_add le_rfl (div_le_div_of_nonneg_right h7 hc.le))
  have h10 := (le_abs_self (w*r*g*b)).trans (by
    rw [abs_mul]
    exact mul_le_mul h6 hb (abs_nonneg _) hg.le : |w*r*g*b| ≤ g*(1/l))
  have hm := hM q hq w hw
  unfold paretoH
  change normal q p*w^2 + g*p*b^2 - (g*p-1)*A^2 -
      ((p+q)*(r*(1-r)*(g*(A-b))^2 + r*(g*(b^2-A^2))) + 2*w*r*(g*(A-b))) ≤
    M + g*p*(1/l)^2 + |K| + g^2/c + 2*g*(1/l) - (g*p-1)/4*A^2
  rw [show c * A^2 = (g*p-1)/4*A^2 from rfl] at h9
  linarith only [hm,hh,h3,h4,h5,h9,h10]

end
end Asymptotics.EndpointCurvature
end
