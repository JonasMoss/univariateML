module

public import Asymptotics.Families.NIGIGExpansionUpper
public import Asymptotics.Families.NIGIGExpansionSample
import all Asymptotics.Families.NIGIGExpansionCompact
import all Asymptotics.Families.NIGIGExpansion
import Mathlib.Tactic

set_option linter.style.header false

/-! # Positive-rate IG upper expansion through threshold crossings

At a large rescaled step the bounded coefficients of the compactified
Taylor polynomial are controlled by the cube of that step. Together
with a uniform tilted density bound, this extends the upper estimate
to every positive observation and every trial in a fixed small box.

## Deviations

The translated IG face is included using the totalized log at zero.
For a trial outside its support the statistical log likelihood is
minus infinity, so the upper estimate remains valid.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGQuadratic NIGContinuationIGLaw

private theorem lower_poly {h t R : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ∃ M > 0, ∀ a b c d s x : ℝ, |a| ≤ R → |b| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      0 ≤ s → 0 < x →
      let k := weight x^2*s;
      -(M*(1+k+k^2)) ≤ (weight x)⁻¹ * (approxLog h t a b c d s x +
        3*log x/2+(t+b*s)*x) := by
  let K := Icc (0 : ℝ) 1 ×ˢ Icc (-R) R ×ˢ Icc (-R) R ×ˢ Icc (-R) R ×ˢ Icc 0 R
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)))
  let F := chart h t
  have hf (z) : ContDiffAt ℝ 3 (Function.uncurry F) (z,0) := chart_diff hh ht z
  let G (z : Params) := |F z 0| + |deriv (F z) 0| + |deriv (deriv (F z)) 0|
  have hg : ContinuousOn G K := by
    intro z _
    have h₁ := partial_diff (n:=2) (hf z)
    have h₂ := partial_diff (n:=1) (F:=fun w ↦ deriv (F w)) h₁
    have hi : ContinuousAt (fun w : Params ↦ (w,(0:ℝ))) z := by fun_prop
    exact ((ContinuousAt.add ((hf z).continuousAt.comp (f:=fun w : Params ↦ (w,(0:ℝ))) hi).abs
      (h₁.continuousAt.comp (f:=fun w : Params ↦ (w,(0:ℝ))) hi).abs).add
      (h₂.continuousAt.comp (f:=fun w : Params ↦ (w,(0:ℝ))) hi).abs).continuousWithinAt
  obtain ⟨M,hM⟩ := hK.exists_bound_of_continuousOn hg
  refine ⟨|M|+1, by positivity, ?_⟩
  intro a b c d s x ha hb hc hd hs hx
  let v := (weight x)⁻¹
  let k := weight x^2*s
  let z : Params := (v,a,b,c,d)
  have hw : 0 < weight x := by unfold weight; positivity
  have hv : 0 < v := by positivity
  have he : x*(1-v) = v := by unfold v weight; field_simp; ring
  have hv1 : v ≤ 1 := inv_le_one_of_one_le₀ (le_add_of_nonneg_right (inv_nonneg.mpr hx.le))
  have hek : v^2*k = s := by unfold v k; field_simp
  have hk : 0 ≤ k := by positivity
  have hj := rescale (smooth_joint_jet hh ht hx a b c d) v
    (3*log x/2+t*x) (b*v^2*x)
  have hj' := jet_congr hj (g := chart h t (v,a,b,c,d)) (by
    have hr : Continuous (rad h v a c d) := by unfold rad; fun_prop
    filter_upwards [hr.continuousAt.eventually (lt_mem_nhds
      (show 0 < rad h v a c d 0 by simp [rad]))] with y hyr
    exact chart_eq hx he hyr)
  have hge := hM z ⟨⟨hv.le,hv1⟩,abs_le.mp ha,abs_le.mp hb,abs_le.mp hc,hd⟩
  rw [Real.norm_eq_abs] at hge
  have hbd := (le_abs_self _).trans (hge.trans (le_abs_self M))
  unfold G at hbd
  have hl : -(|M|+1) ≤ F z 0 := by
    linarith only [hbd,neg_le_abs (F z 0),abs_nonneg (deriv (F z) 0),
      abs_nonneg (deriv (deriv (F z)) 0)]
  have hl' : -(|M|+1) ≤ deriv (F z) 0 := by
    linarith only [hbd,neg_le_abs (deriv (F z) 0),abs_nonneg (F z 0),
      abs_nonneg (deriv (deriv (F z)) 0)]
  have hl'' : -(|M|+1) ≤ deriv (deriv (F z)) 0/2 := by
    linarith only [hbd,neg_le_abs (deriv (deriv (F z)) 0),abs_nonneg (F z 0),
      abs_nonneg (deriv (F z) 0),abs_nonneg M]
  have H : -((|M|+1)*(1+k+k^2)) ≤ F z 0 + deriv (F z) 0*k +
      deriv (deriv (F z)) 0/2*k^2 := by
    linarith only [hl,mul_le_mul_of_nonneg_right hl' hk,
      mul_le_mul_of_nonneg_right hl'' (sq_nonneg k)]
  refine H.trans_eq ?_
  dsimp only [F,z]
  rw [hj'.value,hj'.first.deriv,hj'.second.deriv]
  change _ = v * _
  unfold approxLog linear
  rw [←hek]
  ring

private theorem majorant {L M ε k : ℝ} (hε : 0 < ε) (hL : 0 < L) (hM : 0 < M)
    (hk : ε ≤ k) :
    L+M*(1+k+k^2) ≤ ((L+M)/ε^3+M/ε^2+M/ε)*k^3 := by
  have hk' := hε.trans_le hk
  calc
    _ = ((L+M)/k^3+M/k^2+M/k)*k^3 := by field_simp; ring
    _ ≤ _ := by gcongr

/-- The upper Taylor bound on a fixed neighborhood, including shifted
observations that are at or below the translated threshold. -/
theorem uniform_upper {h t R : ℝ} (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) :
    ∃ ε > 0, ∃ C > 0, ∀ a b c d s x : ℝ, |a| ≤ R → |b| ≤ R → |c| ≤ R →
      d ∈ Icc 0 R → s ∈ Icc 0 ε → 0 < x →
      logModel (h+a*s) (t+b*s) (c*s) (d*s) x - approxLog h t a b c d s x ≤
        C * weight x^7 * s^3 := by
  obtain ⟨δ,hδ,C,hC,hcu⟩ := exact_cubic hh ht hR
  obtain ⟨M,hM,hlo⟩ := lower_poly (R:=R) hh ht
  obtain ⟨B,hB,hup⟩ := tilted_bound hh ht
  let η := min δ (1/(2*R))
  have hη : 0 < η := by positivity
  let A := min (min (h/4) (t/2)) (min 1 (1/(2*t)))
  have hA : 0 < A := by positivity
  let D := (B+2*t+M)/η^3+M/η^2+M/η
  have hD : 0 < D := by unfold D; positivity
  refine ⟨min (η/4) (A/R),by positivity,max C D,lt_of_lt_of_le hC (le_max_left _ _),?_⟩
  intro a b c d s x ha hb hc hd hs hx
  have hs' := hs.1
  have hsmall : R*s ≤ A := by
    rw [mul_comm]
    exact (le_div_iff₀ hR).mp (le_min_iff.mp hs.2).2
  have hsmall' := le_min_iff.mp hsmall
  obtain ⟨h1,h2⟩ := le_min_iff.mp hsmall'.1
  obtain ⟨h3,h4⟩ := le_min_iff.mp hsmall'.2
  have ha' := mul_le_mul_of_nonneg_right ha hs'
  have hb' := mul_le_mul_of_nonneg_right hb hs'
  have hH : h+a*s ∈ Icc (h/2) (2*h) := by
    rw [←abs_of_nonneg hs',←abs_mul] at ha'
    rw [abs_of_nonneg hs'] at ha'
    constructor <;> linarith [abs_le.mp ha']
  have hT : t+b*s ∈ Ioc 0 (2*t) := by
    rw [←abs_of_nonneg hs',←abs_mul] at hb'
    rw [abs_of_nonneg hs'] at hb'
    constructor <;> linarith [abs_le.mp hb']
  have hds := mul_le_mul_of_nonneg_right hd.2 hs'
  have hdr : d*s ∈ Icc 0 (h/4) := ⟨mul_nonneg hd.1 hs',hds.trans h1⟩
  have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
  have hw' := zero_lt_one.trans_le hw
  let k := weight x^2*s
  rcases le_total k η with hk | hk
  · have htr : (t+b*s)*(d*s) < 2 := by
      have H := (le_div_iff₀ (by positivity : 0 < 2*t)).mp (hds.trans h4)
      linarith only [H,mul_le_mul_of_nonneg_right hT.2 hdr.1]
    have hsafe : 2*R*s ≤ x := by
      have H : x⁻¹ ≤ weight x^2 := by
        exact (show x⁻¹ ≤ weight x from le_add_of_nonneg_left zero_le_one).trans
          (by nlinarith only [hw,sq_nonneg (weight x-1)])
      have H' := (le_div_iff₀ (by positivity : 0 < 2*R)).mp
        ((mul_le_mul_of_nonneg_right H hs').trans (hk.trans (min_le_right _ _)))
      have hdv : 2*R*s/x ≤ 1 := by
        rw [div_eq_mul_inv]
        linarith only [H']
      simpa using (div_le_iff₀ hx).mp hdv
    have h := hcu a b c d s x ha hb hc hd hs' hx ((half_pos hh).trans_le hH.1) hT.1 htr
      hsafe (hk.trans (min_le_left _ _))
    exact ((le_abs_self _).trans h).trans (by gcongr; exact le_max_left _ _)
  have hx1 : x ≤ 1 := by
    by_contra! h
    have hW : weight x < 2 := by
      unfold weight
      linarith [inv_lt_one_of_one_lt₀ h]
    have hs4 := (le_min_iff.mp hs.2).1
    have hsp : 0 < s := pos_of_mul_pos_right (hη.trans_le hk) (sq_nonneg _)
    have hK' : k < 4*s := mul_lt_mul_of_pos_right (by nlinarith) hsp
    linarith
  let v := (weight x)⁻¹
  have hv : 0 < v := by positivity
  have hv1 : v ≤ 1 := inv_le_one_of_one_le₀ hw
  have hmodel := hup _ _ _ (c*s) x hH hT hdr
  have hupper : v*(logModel (h+a*s) (t+b*s) (c*s) (d*s) x +
      3*log x/2+(t+b*s)*x) ≤ B+2*t := by
    have hm : c*s ≤ 1 := (mul_le_mul_of_nonneg_right (abs_le.mp hc).2 hs').trans h3
    have hb'' := mul_le_mul_of_nonneg_left hm hT.1.le
    refine le_trans (mul_le_mul_of_nonneg_left ?_ hv.le)
      (mul_le_of_le_one_left (by positivity : 0 ≤ B+2*t) hv1)
    linarith only [hmodel,hb'',hT.2,log_nonpos hx.le hx1]
  have hlower := hlo a b c d s x ha hb hc hd hs' hx
  have hmaj := majorant hη (by positivity : 0 < B+2*t) hM hk
  apply (mul_le_mul_iff_right₀ hv).mp
  calc
    _ ≤ B+2*t+M*(1+k+k^2) := by
      dsimp only [v,k] at *
      linarith only [hupper,hlower]
    _ ≤ D*k^3 := hmaj
    _ = v*(D * weight x^7 * s^3) := by unfold v k; field_simp
    _ ≤ _ := by gcongr; exact le_max_right _ _

theorem sample_upper {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {h t R : ℝ}
    (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (sample : IIDSample P (law h t)) :
    ∃ ε > 0, ∃ C > 0, ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ a b c d s : ℝ,
      |a| ≤ R → |b| ≤ R → |c| ≤ R → d ∈ Icc 0 R → s ∈ Icc 0 ε →
      (∑ i ∈ Finset.range n,
        (logModel (h+a*s) (t+b*s) (c*s) (d*s) (sample.obs i ω) -
        approxLog h t a b c d s (sample.obs i ω))) ≤ C*n*s^3 := by
  obtain ⟨ε,hε,C,hC,hu⟩ := uniform_upper hh ht hR
  let M := 1+|∫ x, weight x^7 ∂law h t|
  have hM : 0 < M := by unfold M; positivity
  refine ⟨ε,hε,C*M,by positivity,?_⟩
  have hp : ∀ᵐ ω ∂P, ∀ i, 0 < sample.obs i ω := by
    rw [ae_all_iff]
    intro i
    exact ((sample.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x) by fun_prop)).mpr
      (positive_side hh ht)
  have hm : Measurable weight := by unfold weight; fun_prop
  filter_upwards [hp,sample.empiricalMean_tendsto_ae (hm.pow_const 7)
      (weight_integrable hh ht 7)] with ω hp hmean
  have hsum := hmean.eventually_lt_const (show (∫ x,weight x^7 ∂law h t) < M by
    unfold M; linarith [le_abs_self (∫ x,weight x^7 ∂law h t)])
  filter_upwards [hsum,eventually_gt_atTop (0:ℕ)] with n hsum hn
  intro a b c d s ha hb hc hd hs
  have hs' := hs.1
  have hn' : 0 < (n:ℝ) := by exact_mod_cast hn
  have hsum' : (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) ≤ (n:ℝ)*M := by
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) < M at hsum
    rw [smul_eq_mul,←div_eq_inv_mul,div_lt_iff₀ hn'] at hsum
    linarith
  calc
    _ ≤ ∑ i ∈ Finset.range n, C*weight (sample.obs i ω)^7*s^3 :=
      Finset.sum_le_sum fun i _ ↦ hu a b c d s _ ha hb hc hd hs (hp i)
    _ = C * (∑ i ∈ Finset.range n,weight (sample.obs i ω)^7) * s^3 := by
      rw [Finset.mul_sum,Finset.sum_mul]
    _ ≤ C * ((n:ℝ)*M) * s^3 := by gcongr
    _ = _ := by ring

end Asymptotics.NIGIGExpansion
