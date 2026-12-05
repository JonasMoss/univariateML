module

public import Asymptotics.Families.GammaPowerLayer
import Mathlib.Analysis.SpecificLimits.Basic
import Mathlib.Analysis.Calculus.MeanValue
import Mathlib.Algebra.Order.Archimedean.Real.Basic
public import PaperLib.Probability.FunctionalLimit.PoissonLimit

set_option linter.style.header false
@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.LeftGammaProfile

/-- The positive-width profiled likelihood relative to the sharp contact,
in scaled gamma shape r=n*k and contact sum R. -/
noncomputable def gain (n : ℕ) (r R : ℝ) :=
  (n:ℝ)*GammaPowerLayer.normalizer (r/(n:ℝ))-r*log (R/r)-r

noncomputable def limitGain (r R : ℝ) :=
  r*eulerMascheroniConstant-r*log (R/r)-r

/-- At every strictly positive scaled shape, convergence of the contact
sum suffices for convergence of the profiled gain. -/
theorem gain_limit {r : ℝ} (hr : 0<r) {R : ℕ→ℝ} {L : ℝ}
    (hL : 0<L) (hR : Tendsto R atTop (𝓝 L)) :
    Tendsto (fun n ↦ gain n r (R n)) atTop (𝓝 (limitGain r L)) := by
  have hk : Tendsto (fun n : ℕ ↦ r/(n:ℝ)) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_,?_⟩
    · simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp tendsto_natCast_atTop_atTop).const_mul r
    · filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      exact div_pos hr (by exact_mod_cast hn)
  have h := (GammaPowerLayer.normalizer_ratio.comp hk).const_mul r
  have hN : Tendsto (fun n : ℕ ↦ (n:ℝ)*GammaPowerLayer.normalizer (r/(n:ℝ))) atTop
      (𝓝 (r*eulerMascheroniConstant)) := by
    refine h.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    have hn' : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    dsimp
    field_simp
  have hlog := (hR.div_const r).log (div_ne_zero hL.ne' hr.ne')
  exact (hN.sub (hlog.const_mul r)).sub_const r

/-- Exact sign criterion for the limiting positive-width branch. -/
theorem limitGain_pos_iff {r R : ℝ} (hr : 0<r) (hR : 0<R) :
    0<limitGain r R ↔ R<r*exp (eulerMascheroniConstant-1) := by
  unfold limitGain
  rw [show r*eulerMascheroniConstant-r*log (R/r)-r =
    r*(eulerMascheroniConstant-1-log (R/r)) by ring]
  rw [mul_pos_iff_of_pos_left hr,sub_pos,← exp_lt_exp,exp_log (div_pos hR hr)]
  exact div_lt_iff₀ hr |>.trans (by rw [mul_comm])

/-- A contact sum reaching the threshold strictly beats the sharp branch
eventually; no optimizer convergence or localization is implicit here. -/
theorem positive_branch {r : ℝ} (hr : 0<r) {R : ℕ→ℝ} {L : ℝ}
    (hL : 0<L) (hR : Tendsto R atTop (𝓝 L))
    (h : L<r*exp (eulerMascheroniConstant-1)) :
    ∀ᶠ n in atTop, 0<gain n r (R n) :=
  (gain_limit hr hL hR).eventually (Ioi_mem_nhds ((limitGain_pos_iff hr hL).2 h))

#print axioms gain_limit
#print axioms positive_branch

/-- Separating the first strictly positive gap from the remaining
contact process gives this nonlinear tilt. Drift includes the
normalizer and the log-width term. At r=0 it is the sharp branch. -/
noncomputable def gapProfile (D drift : ℝ→ℝ) (x r : ℝ) :=
  if r=0 then 0 else drift r-r*log (1+exp (-x/r)*D r)

noncomputable def gapDerivative (D : ℝ→ℝ) (x r : ℝ) :=
  if r=0 then 0 else (exp (-x/r)*D r)/(1+exp (-x/r)*D r)

theorem gapProfile_deriv {D drift : ℝ→ℝ} {r : ℝ} (hr : 0≤r)
    (hD : ∀ r>0,0<D r) (x : ℝ) :
    HasDerivAt (fun x ↦ gapProfile D drift x r) (gapDerivative D x r) x := by
  by_cases h : r=0
  · simpa [gapProfile,gapDerivative,h] using hasDerivAt_const x (0:ℝ)
  · simp only [gapProfile,gapDerivative,if_neg h]
    have ht : 0<exp (-x/r)*D r := mul_pos (exp_pos _) (hD r (lt_of_le_of_ne hr (Ne.symm h)))
    have H := ((((hasDerivAt_id x).neg.div_const r).exp.mul_const (D r)).const_add 1).log
      (by linarith : 1+exp (-x/r)*D r≠0)
    convert (H.const_mul r).const_sub (drift r) using 1
    · funext y; simp
    · simp only [Pi.neg_apply,id_eq]
      field_simp [h,show 1+exp (-x/r)*D r≠0 by linarith]

theorem gapDerivative_strict {D : ℝ→ℝ} (hD : ∀ r>0,0<D r)
    (hmono : MonotoneOn D (Ioi 0)) {x r s : ℝ} (hx : 0<x)
    (hr : 0≤r) (hrs : r<s) :
    gapDerivative D x r<gapDerivative D x s := by
  have hs : 0<s := hr.trans_lt hrs
  by_cases hz : r=0
  · simp [gapDerivative,hz,hs.ne']
    positivity [hD s hs]
  · have hr' : 0<r := lt_of_le_of_ne hr (Ne.symm hz)
    have hE : exp (-x/r)<exp (-x/s) := by
      apply exp_lt_exp.mpr
      apply (div_lt_div_iff₀ hr' hs).mpr
      nlinarith [mul_pos hx (sub_pos.mpr hrs)]
    have hP : exp (-x/r)*D r<exp (-x/s)*D s :=
      (mul_lt_mul_of_pos_right hE (hD r hr')).trans_le
        (mul_le_mul_of_nonneg_left (hmono hr' hs hrs.le) (exp_pos _).le)
    have hR : 0<exp (-x/r)*D r := mul_pos (exp_pos _) (hD r hr')
    have hS : 0<exp (-x/s)*D s := mul_pos (exp_pos _) (hD s hs)
    simp only [gapDerivative,if_neg hz,if_neg hs.ne']
    apply (div_lt_div_iff₀ (by linarith : 0<1+exp (-x/r)*D r)
      (by linarith : 0<1+exp (-x/s)*D s)).mpr
    nlinarith only [hP]

/-- Strict increasing differences in the first gap imply that maxima
are ordered, including the separate sharp branch at width zero. -/
theorem gap_max_order {D drift : ℝ→ℝ} (hD : ∀ r>0,0<D r)
    (hmono : MonotoneOn D (Ioi 0)) {K : Set ℝ} (hK : K⊆Ici 0)
    {x y r s : ℝ} (hx : 0<x) (hxy : x<y)
    (hr : r∈K) (hs : s∈K)
    (hmr : IsMaxOn (gapProfile D drift x) K r)
    (hms : IsMaxOn (gapProfile D drift y) K s) : r≤s := by
  by_contra! hsr
  let f (z : ℝ) := gapProfile D drift z r-gapProfile D drift z s
  have hd (z : ℝ) : HasDerivAt f (gapDerivative D z r-gapDerivative D z s) z :=
    (gapProfile_deriv (hK hr) hD z).sub (gapProfile_deriv (hK hs) hD z)
  have hstrict : StrictMonoOn f (Ioi 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
    · exact fun z _ ↦ (hd z).continuousAt.continuousWithinAt
    · intro z hz
      rw [(hd z).deriv]
      exact sub_pos.mpr (gapDerivative_strict hD hmono (by simpa using hz) (hK hs) hsr)
  have h := hstrict hx (hx.trans hxy) hxy
  have h1 := hmr hs
  have h2 := hms hr
  dsimp [f] at h
  change gapProfile D drift x s≤gapProfile D drift x r at h1
  change gapProfile D drift y r≤gapProfile D drift y s at h2
  linarith

/-- A non-atomic first gap resolves ties in the profiled gamma layer.
The countability conclusion does not assume concavity, a unique
interior critical point, or the exclusion of width zero. -/
theorem exceptional_gaps_countable {D drift : ℝ→ℝ} (hD : ∀ r>0,0<D r)
    (hmono : MonotoneOn D (Ioi 0)) {K : Set ℝ} (hK : K⊆Ici 0) :
    ({x : ℝ | 0<x ∧ ∃ r∈K,∃ s∈K,r≠s ∧ IsMaxOn (gapProfile D drift x) K r ∧
      IsMaxOn (gapProfile D drift x) K s}).Countable := by
  let E (q : ℚ) := {x : ℝ | 0<x ∧ ∃ r∈K,∃ s∈K,r<(q:ℝ) ∧ (q:ℝ)<s ∧
    IsMaxOn (gapProfile D drift x) K r ∧ IsMaxOn (gapProfile D drift x) K s}
  have hE (q : ℚ) : (E q).Subsingleton := by
    intro x hx y hy
    obtain ⟨hx0,r,hr,s,hs,hrq,hqs,hmr,hms⟩ := hx
    obtain ⟨hy0,u,hu,v,hv,huq,hqv,hmu,hmv⟩ := hy
    rcases lt_trichotomy x y with h|h|h
    · have H := gap_max_order hD hmono hK hx0 h hs hu hms hmu
      linarith
    · exact h
    · have H := gap_max_order hD hmono hK hy0 h hv hr hmv hmr
      linarith
  apply (countable_iUnion fun q ↦ (hE q).countable).mono
  rintro x ⟨hx,r,hr,s,hs,hne,hmr,hms⟩
  rcases lt_or_gt_of_ne hne with h|h
  · obtain ⟨q,h1,h2⟩ := exists_rat_btwn h
    exact mem_iUnion.mpr ⟨q,hx,r,hr,s,hs,h1,h2,hmr,hms⟩
  · obtain ⟨q,h1,h2⟩ := exists_rat_btwn h
    exact mem_iUnion.mpr ⟨q,hx,s,hs,r,hr,h1,h2,hms,hmr⟩

#print axioms exceptional_gaps_countable

open MeasureTheory ProbabilityTheory
open scoped ENNReal

/-- For a fixed nonnegative tail of Poisson contact positions,
the contact sum after deleting the first gap is monotone in width. -/
noncomputable def contactTail (g : ℕ→ℝ) (r : ℝ) :=
  ∑' j, exp (-g j/r)

theorem contactTail_positive {g : ℕ→ℝ} {r : ℝ}
    (hsum : Summable (fun j ↦ exp (-g j/r))) : 0<contactTail g r := by
  unfold contactTail
  exact (exp_pos _).trans_le (hsum.le_tsum 0 (fun _ _ ↦ (exp_pos _).le))

theorem contactTail_monotone {g : ℕ→ℝ} (hg : ∀ j,0≤g j)
    (hsum : ∀ r>0,Summable (fun j ↦ exp (-g j/r))) :
    MonotoneOn (contactTail g) (Ioi 0) := by
  intro r hr s hs hrs
  unfold contactTail
  apply (hsum r hr).tsum_le_tsum _ (hsum s hs)
  intro j
  apply exp_le_exp.mpr
  apply (div_le_div_iff₀ hr hs).mpr
  nlinarith [mul_nonneg (hg j) (sub_nonneg.mpr hrs)]

/-- Conditional on a fixed summable tail, the actual independent
unit-exponential gap law is outside the exceptional tie set a.s. -/
theorem conditional_gap_unique {g : ℕ→ℝ} (hg : ∀ j,0≤g j)
    (hsum : ∀ r>0,Summable (fun j ↦ exp (-g j/r)))
    (d : ℝ→ℝ) {K : Set ℝ} (hK : K⊆Ici 0) :
    ∀ᵐ x ∂expMeasure 1, 0<x →
      ∀ r∈K,∀ s∈K,IsMaxOn (gapProfile (contactTail g) d x) K r →
        IsMaxOn (gapProfile (contactTail g) d x) K s → r=s := by
  have hD : ∀ r>0,0<contactTail g r := fun r hr ↦ contactTail_positive (hsum r hr)
  have hM := exceptional_gaps_countable (drift:=d) hD (contactTail_monotone hg hsum) hK
  have hzero : expMeasure 1 {x : ℝ | 0<x ∧ ∃ r∈K,∃ s∈K,r≠s ∧
    IsMaxOn (gapProfile (contactTail g) d x) K r ∧ IsMaxOn (gapProfile (contactTail g) d x) K s}=0 := by
    apply withDensity_absolutelyContinuous volume _
    exact hM.measure_zero volume
  have hae : ∀ᵐ x ∂expMeasure 1, ¬(0<x ∧ ∃ r∈K,∃ s∈K,r≠s ∧
    IsMaxOn (gapProfile (contactTail g) d x) K r ∧ IsMaxOn (gapProfile (contactTail g) d x) K s) :=
    ae_iff.mpr (by simpa only [not_not] using hzero)
  filter_upwards [hae] with x hx hx0 r hr s hs h1 h2
  by_contra hn
  exact hx ⟨hx0,r,hr,s,hs,hn,h1,h2⟩

#print axioms conditional_gap_unique
#print axioms ProbabilityTheory.hasLaw_stdPoissonInterarrival

/-- The normalizer replacement in a compact local shape window is
uniform, even if the layer sums depend on n and the chosen shape.
This is the deterministic part of the functional limit. -/
theorem uniform_normalizer {U : ℝ} (hU : 0<U) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop, ∀ r∈Icc (0:ℝ) U, ∀ R : ℝ,
      |gain n r R-limitGain r R|<ε := by
  have hlim := GammaPowerLayer.normalizer_ratio
  obtain ⟨δ,hδ,hb⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp
    (hlim.eventually (Metric.ball_mem_nhds _ (div_pos hε hU)))
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (tendsto_natCast_atTop_atTop (R:=ℝ)).eventually (eventually_ge_atTop (U/δ))]
    with n hn hN r hr R
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  by_cases hz : r=0
  · simp [gain,limitGain,hz,GammaPowerLayer.normalizer,Gamma_one,hε]
  · have hr0 : 0<r := lt_of_le_of_ne hr.1 (Ne.symm hz)
    have hrd : r/(n:ℝ)≤δ := by
      apply (div_le_iff₀ hnR).mpr
      have h := (div_le_iff₀ hδ).mp hN
      nlinarith [hr.2]
    have h := hb ⟨div_pos hr0 hnR,hrd⟩
    change dist (GammaPowerLayer.normalizer (r/(n:ℝ))/(r/(n:ℝ))) eulerMascheroniConstant<ε/U at h
    rw [Real.dist_eq] at h
    have he : gain n r R-limitGain r R =
      r*(GammaPowerLayer.normalizer (r/(n:ℝ))/(r/(n:ℝ))-eulerMascheroniConstant) := by
      unfold gain limitGain
      field_simp [hz,hnR.ne']
      ring
    rw [he,abs_mul,abs_of_pos hr0]
    calc
      _ < r*(ε/U) := mul_lt_mul_of_pos_left h hr0
      _ ≤ ε := by
        have H := mul_le_mul_of_nonneg_right hr.2 (div_nonneg hε.le hU.le)
        rwa [mul_div_cancel₀ ε hU.ne'] at H

#print axioms uniform_normalizer
end Asymptotics.LeftGammaProfile
