module
public import Asymptotics.Families.GB2SmallPower
public import Asymptotics.Families.LeftGB2LeadingRates
import all UnivariateML.Family.GBTGB2
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftGB2ModeJets
open GB2

noncomputable def u (v a y : ℝ) := sigmoid (a*(y-v))
noncomputable def jet1 (v a p q y : ℝ) := a*(p-(p+q)*u v a y)
noncomputable def jet2 (v a p q y : ℝ) := -a^2*(p+q)*u v a y*(1-u v a y)
noncomputable def jet3 (v a p q y : ℝ) := -a^3*(p+q)*u v a y*(1-u v a y)*(1-2*u v a y)
noncomputable def jet4 (v a p q y : ℝ) := -a^4*(p+q)*u v a y*(1-u v a y)*(1-6*u v a y*(1-u v a y))

theorem u_deriv (v a y : ℝ) : HasDerivAt (u v a) (a*u v a y*(1-u v a y)) y := by
  have h := (hasDerivAt_sigmoid (a*(y-v))).comp y (((hasDerivAt_id y).sub_const v).const_mul a)
  convert h using 1
  · rfl
  · simp [u]
    ring

theorem jet1_spec (v a p q y : ℝ) : HasDerivAt (GB2LogLaw.logDensity v a p q) (jet1 v a p q y) y := by
  exact UnivariateML.GBTGB2.logDensity_deriv v a p q y

theorem jet2_spec (v a p q y : ℝ) : HasDerivAt (jet1 v a p q) (jet2 v a p q y) y := by
  have h := (((u_deriv v a y).const_mul (p+q)).const_sub p).const_mul a
  convert h using 1
  · rfl
  · simp only [jet2,Pi.mul_apply]
    ring

theorem jet3_spec (v a p q y : ℝ) : HasDerivAt (jet2 v a p q) (jet3 v a p q y) y := by
  have h := ((u_deriv v a y).const_mul (-a^2*(p+q))).mul ((u_deriv v a y).const_sub 1)
  convert h using 1
  · rfl
  · simp only [jet3,Pi.mul_apply]
    ring

theorem jet4_spec (v a p q y : ℝ) : HasDerivAt (jet3 v a p q) (jet4 v a p q y) y := by
  have h := (((u_deriv v a y).const_mul (-a^3*(p+q))).mul ((u_deriv v a y).const_sub 1)).mul
    (((u_deriv v a y).const_mul 2).const_sub 1)
  convert h using 1
  · rfl
  · simp only [jet4,Pi.mul_apply]
    ring

theorem modal_u {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v : ℝ) :
    u v a (mode v a p q)=p/(p+q) := by
  unfold u
  rw [show a*(mode v a p q-v)=log (p/q) by unfold mode; field_simp [ha.ne']; ring,
    sigmoid_def,← log_inv,exp_log (inv_pos.mpr (div_pos hp hq))]
  field_simp [hp.ne',hq.ne', (add_pos hp hq).ne']

noncomputable def skewJet (a r : ℝ) := a*(2*r-1)
noncomputable def kurtJet (a r : ℝ) := a^2*(6*r*(1-r)-1)

/-- Exact normalized third and fourth log-density derivatives, not
a polygamma approximation. The modal curvature is the normal scale. -/
theorem modal_jets {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v : ℝ) :
    jet1 v a p q (mode v a p q)=0 ∧
    jet2 v a p q (mode v a p q) = -precision a p q ∧
    jet3 v a p q (mode v a p q) = precision a p q*skewJet a (p/(p+q)) ∧
    jet4 v a p q (mode v a p q) = precision a p q*kurtJet a (p/(p+q)) := by
  have h := modal_u ha hp hq v
  have hs := (add_pos hp hq).ne'
  refine ⟨?_,?_,?_,?_⟩ <;>
    simp only [jet1,jet2,jet3,jet4,precision,skewJet,kurtJet] <;>
    rw [h] <;> field_simp [hs] <;> ring

/-- Exact curved feasible region in the mode/curvature jet chart. -/
theorem jet_image {a r : ℝ} (ha : 0<a) (hr : r∈Ioo (0:ℝ) 1) :
    -(skewJet a r)^2<kurtJet a r ∧
    a^2=2*kurtJet a r+3*skewJet a r^2 := by
  unfold skewJet kurtJet
  constructor
  · nlinarith only [mul_pos (sq_pos_of_pos ha) (mul_pos hr.1 (sub_pos.mpr hr.2))]
  · ring

theorem jet_inverse {s k : ℝ} (hk : -s^2<k) :
    ∃ a>0,∃ r∈Ioo (0:ℝ) 1,skewJet a r=s ∧ kurtJet a r=k := by
  let a := sqrt (2*k+3*s^2)
  have hpos : 0<2*k+3*s^2 := by nlinarith [sq_nonneg s]
  have ha : 0<a := sqrt_pos.mpr hpos
  have haq : a^2=2*k+3*s^2 := sq_sqrt hpos.le
  have hs : |s|<a := by
    by_contra! h
    have H := pow_le_pow_left₀ ha.le h 2
    rw [sq_abs,haq] at H
    linarith
  let r := (1+s/a)/2
  have hr : r∈Ioo (0:ℝ) 1 := by
    have h1 : -1<s/a := (lt_div_iff₀ ha).mpr (by linarith [(abs_lt.mp hs).1])
    have h2 : s/a<1 := (div_lt_iff₀ ha).mpr (by linarith [(abs_lt.mp hs).2])
    constructor <;> dsimp [r] <;> linarith
  refine ⟨a,ha,r,hr,?_,?_⟩
  · unfold skewJet r
    field_simp [ha.ne']
    ring
  · have he : skewJet a r=s := by unfold skewJet r; field_simp [ha.ne']; ring
    have H := (jet_image ha hr).2
    rw [he,haq] at H
    linarith

/-- For every positive modal precision, the exact jet chart is
realized by positive beta shapes and power. -/
theorem realize {a r c : ℝ} (ha : 0<a) (hr : r∈Ioo (0:ℝ) 1) (hc : 0<c) :
    ∃ p>0,∃ q>0, precision a p q=c ∧ p/(p+q)=r := by
  let D := c/(a^2*r*(1-r))
  have hD : 0<D := by unfold D; positivity [hr.1,sub_pos.mpr hr.2]
  let p := r*D
  let q := (1-r)*D
  have hp : 0<p := mul_pos hr.1 hD
  have hq : 0<q := mul_pos (sub_pos.mpr hr.2) hD
  have hs : p+q=D := by unfold p q; ring
  refine ⟨p,hp,q,hq,?_,?_⟩
  · unfold precision
    rw [hs]
    unfold p q D
    field_simp [ha.ne',hr.1.ne',(sub_pos.mpr hr.2).ne',hc.ne']
  · rw [hs]
    exact mul_div_cancel_right₀ r hD.ne'

theorem tangent_necessary (a r N : ℕ→ℝ) (ha : ∀ n,0<a n)
    (hr : ∀ n,r n∈Ioo (0:ℝ) 1) (hN : ∀ n,0<N n) (hNt : Tendsto N atTop atTop)
    {s k : ℝ} (hs : Tendsto (fun n ↦ N n*skewJet (a n) (r n)) atTop (𝓝 s))
    (hk : Tendsto (fun n ↦ N n*kurtJet (a n) (r n)) atTop (𝓝 k)) : 0≤k := by
  have h2 : Tendsto (fun n ↦ (N n*skewJet (a n) (r n))^2*(N n)⁻¹) atTop (𝓝 0) := by
    simpa using (hs.pow 2).mul (tendsto_inv_atTop_zero.comp hNt)
  have H := h2.neg
  rw [neg_zero] at H
  apply le_of_tendsto_of_tendsto' H hk
  intro n
  have he : -((N n*skewJet (a n) (r n))^2*(N n)⁻¹) =
    N n*(-(skewJet (a n) (r n))^2) := by field_simp [(hN n).ne']
  rw [he]
  exact mul_le_mul_of_nonneg_left (jet_image (ha n) (hr n)).1.le (hN n).le

theorem tangent_recovery (s k : ℝ) (hk : 0≤k) :
    ∃ a r : ℕ→ℝ, (∀ n,0<a n ∧ r n∈Ioo (0:ℝ) 1) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*skewJet (a n) (r n)) atTop (𝓝 s) ∧
      Tendsto (fun n : ℕ ↦ ((n:ℝ)+1)*kurtJet (a n) (r n)) atTop (𝓝 k) ∧
      Tendsto a atTop (𝓝 0) := by
  let N (n : ℕ) : ℝ := n+1
  let S (n : ℕ) := s/N n
  let K (n : ℕ) := k/N n+1/(N n)^2
  have hN (n : ℕ) : 0<N n := by unfold N; positivity
  have hK (n : ℕ) : -(S n)^2<K n := by
    unfold K
    have h1 := div_nonneg hk (hN n).le
    have h2 := div_pos one_pos (pow_pos (hN n) 2)
    nlinarith [sq_nonneg (S n)]
  choose a ha r hr hs hkr using fun n ↦ jet_inverse (hK n)
  have hNt : Tendsto N atTop atTop := tendsto_atTop_add_const_right _ 1 tendsto_natCast_atTop_atTop
  have h0 := tendsto_inv_atTop_zero.comp hNt
  have hS : Tendsto S atTop (𝓝 0) := by simpa [S,div_eq_mul_inv] using h0.const_mul s
  have hKt : Tendsto K atTop (𝓝 0) := by
    simpa [K,div_eq_mul_inv,inv_pow] using (h0.const_mul k).add (h0.pow 2)
  refine ⟨a,r,fun n ↦ ⟨ha n,hr n⟩,?_,?_,?_⟩
  · simp_rw [hs]
    apply tendsto_const_nhds.congr
    intro n
    change s=N n*(s/N n)
    field_simp [(hN n).ne']
  · have H := h0.const_add k
    simp only [add_zero] at H
    apply H.congr
    intro n
    rw [hkr n]
    change k+(N n)⁻¹=N n*(k/N n+1/(N n)^2)
    field_simp [(hN n).ne']
  · have H := (hKt.const_mul 2).add ((hS.pow 2).const_mul 3)
    simp only [mul_zero,zero_pow (by norm_num : 2≠0),add_zero] at H
    have ht := continuous_sqrt.continuousAt.tendsto.comp H
    rw [sqrt_zero] at ht
    apply ht.congr
    intro n
    change sqrt (2*K n+3*S n^2)=a n
    rw [← hs n,← hkr n,← (jet_image (ha n) (hr n)).2,sqrt_sq (ha n).le]

#print axioms tangent_necessary
#print axioms tangent_recovery
#print axioms realize
#print axioms jet4_spec
#print axioms jet3_spec
#print axioms jet2_spec
#print axioms jet1_spec
#print axioms modal_jets
#print axioms jet_inverse
end Asymptotics.LeftGB2ModeJets
