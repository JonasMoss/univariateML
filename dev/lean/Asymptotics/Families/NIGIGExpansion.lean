module

public import Asymptotics.Families.NIGIGExpansionCompact
public import Asymptotics.Families.NIGContinuationIGQuadratic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform Taylor expansion of the positive-rate IG chart

Set v = x/(1+x) and use the smaller step s = v² k. Multiplication
by v and removal of two affine terms extend the smooth log likelihood
to both ends of the compact observation interval. The third derivative
in k is uniformly bounded near zero for bounded directions. Undoing
the change of variables costs seven powers of 1 + 1/x.

## Deviations

The estimate is two-sided on the safe window k sufficiently small.
It does not by itself bound remote trials that cross the threshold.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.NIGIGExpansion
open NIGContinuationIGQuadratic NIGContinuationIGInformation NIGBoundaryIGSeam

private abbrev Params := ℝ × ℝ × ℝ × ℝ × ℝ

private noncomputable def rad (h v a c d k : ℝ) :=
  (h+a*(v^2*k))*d*(1-v)^2*k + (1-c*v*(1-v)*k)^2

private noncomputable def chart (h t : ℝ) (z : Params) (k : ℝ) :=
  let v := z.1
  let a := z.2.1
  let b := z.2.2.1
  let c := z.2.2.2.1
  let d := z.2.2.2.2
  let s := v^2*k
  let H := h+a*s
  let T := t+b*s
  let D := sqrt (rad h v a c d k)
  let Y := 1-c*v*(1-v)*k
  let W := d*v*(1-v)*k
  v*(log (H/(2*π))/2 - 3*log D/2 + T*(c*s) + sqrt (2*H*T-H*T^2*(d*s)) +
    3*W/(8*D) - 3*W^2/(16*D^2)) - H*(1-v)/(D+Y)

private theorem chart_diff {h t : ℝ} (hh : 0 < h) (ht : 0 < t) (z : Params) :
    ContDiffAt ℝ 3 (Function.uncurry (chart h t)) (z,0) := by
  unfold Function.uncurry chart rad
  dsimp only
  fun_prop (disch := simp [hh.ne',ht.ne',pi_ne_zero] <;> norm_num)

private theorem chart_eq {h t v a b c d k x : ℝ} (hx : 0 < x) (hv : x * (1 - v) = v)
    (hr : 0 < rad h v a c d k) :
    chart h t (v,a,b,c,d) k =
      v*(smoothJoint h t a b c d (v^2*k) x +
        (3*log x/2 + t*x) + (b*v^2*x)*k) := by
  let D := sqrt (rad h v a c d k)
  let Y := 1-c*v*(1-v)*k
  let W := d*v*(1-v)*k
  let s := v^2*k
  have hy : x-c*s = x*Y := by
    dsimp [Y,s]
    linear_combination c*v*k*hv
  have hw : d*s = x*W := by
    dsimp [W,s]
    linear_combination -d*v*k*hv
  have hq : Q (h+a*s) (d*s) (x-c*s) = x*D := by
    have he : (h+a*s)*(d*s)+(x-c*s)^2 = x^2 * rad h v a c d k := by
      rw [hy]
      dsimp [Y,rad,s]
      linear_combination -(h+a*(v^2*k))*d*k*(x*(1-v)+v)*hv
    rw [Q,he,sqrt_mul (sq_nonneg _),sqrt_sq hx.le]
  have hD : 0 < D := sqrt_pos.mpr hr
  have he₁ : (h+a*s)/(x*D+(x-c*s)) = (h+a*s)/x/(D+Y) := by
    rw [hy,←mul_add,div_mul_eq_div_div]
  have he₂ : 3*(d*s)/(8*(x*D)) = 3*W/(8*D) := by
    rw [hw]
    field_simp
  have he₃ : 3*(d*s)^2/(16*(x*D)^2) = 3*W^2/(16*D^2) := by
    rw [hw]
    field_simp
  have he₄ : 1-v = v/x := (eq_div_iff hx.ne').mpr (by rw [mul_comm,hv])
  dsimp only [chart,smoothJoint,smoothNoise]
  rw [hq,Real.log_mul hx.ne' hD.ne',he₁,he₂,he₃]
  change v*(_ - 3*log D/2 + _ + _ + 3*W/(8*D) - 3*W^2/(16*D^2)) -
    (h+a*s)*(1-v)/(D+Y) = _
  rw [show (h+a*s)*(1-v)/(D+Y) = v*((h+a*s)/x/(D+Y)) by rw [he₄]; ring]
  unfold s
  ring

noncomputable def linear (h t a b c d x : ℝ) : ℝ :=
  a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x

noncomputable def approxLog (h t a b c d s x : ℝ) : ℝ :=
  log (UnivariateML.NIGFaces.igDensity h t x) + linear h t a b c d x*s +
    second h t a b c d x/2*s^2

noncomputable def weight (x : ℝ) : ℝ := 1 + x⁻¹

theorem smooth_cubic {h t R : ℝ} (hh : 0 < h) (ht : 0 < t) :
    ∃ ε > 0, ∃ C > 0, ∀ a b c d s x : ℝ, |a| ≤ R → |b| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      0 ≤ s → 0 < x → 0 < h+a*s → 0 < x-c*s → weight x ^ 2*s ≤ ε →
      |smoothJoint h t a b c d s x - approxLog h t a b c d s x| ≤ C*weight x^7*s^3 := by
  let K := Icc (0 : ℝ) 1 ×ˢ Icc (-R) R ×ˢ Icc (-R) R ×ˢ Icc (-R) R ×ˢ Icc 0 R
  have hK : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)))
  obtain ⟨ε,hε,C,hC,hu⟩ := compact_cubic hK (F := chart h t) (fun z _ ↦ chart_diff hh ht z)
  refine ⟨ε,hε,C,hC,?_⟩
  intro a b c d s x ha hb hc hd hs hx hH hy hs'
  let v := (weight x)⁻¹
  let k := weight x^2*s
  have hw : 0 < weight x := by unfold weight; positivity
  have hv : 0 < v := by positivity
  have he : x*(1-v) = v := by unfold v weight; field_simp; ring
  have hv1 : v ≤ 1 := inv_le_one_of_one_le₀ (le_add_of_nonneg_right (inv_nonneg.mpr hx.le))
  have hek : v^2*k = s := by unfold v k; field_simp
  have hk : k ∈ Icc 0 ε := ⟨by positivity,hs'⟩
  have hrad : 0 < rad h v a c d k := by
    have hy' : 0 < 1-c*v*(1-v)*k := by
      have hi : x*(1-c*v*(1-v)*k) = x-c*s := by
        rw [←hek]
        linear_combination -c*v*k*he
      exact pos_of_mul_pos_right (hi.symm ▸ hy) hx.le
    rw [rad,hek]
    have hd' := hd.1
    positivity
  have hj := rescale (smooth_joint_jet hh ht hx a b c d) v
    (3*log x/2+t*x) (b*v^2*x)
  have hj' := jet_congr hj (g := chart h t (v,a,b,c,d)) (by
    have hr : Continuous (rad h v a c d) := by unfold rad; fun_prop
    filter_upwards [hr.continuousAt.eventually (lt_mem_nhds
      (show 0 < rad h v a c d 0 by simp [rad]))] with y hyr
    exact chart_eq hx he hyr)
  have hh' := hu (v,a,b,c,d) ⟨⟨hv.le,hv1⟩,abs_le.mp ha,abs_le.mp hb,abs_le.mp hc,hd⟩ k hk _ _ _ hj'
  rw [chart_eq hx he hrad] at hh'
  have hfinal : v * |smoothJoint h t a b c d s x - approxLog h t a b c d s x| ≤ C*k^3 := by
    rw [←abs_of_pos hv,←abs_mul]
    apply le_trans _ hh'
    apply le_of_eq
    congr 1
    unfold approxLog linear
    rw [←hek]
    ring
  apply (mul_le_mul_iff_right₀ hv).mp
  refine hfinal.trans_eq ?_
  unfold v k
  field_simp

/-- The actual log likelihood in the positive-rate chart. At zero noise
the model is the translated IG. We only use supported observations. -/
noncomputable def logModel (H T m r x : ℝ) :=
  if r = 0 then log (UnivariateML.NIGFaces.igDensity H T (x-m)) else
    log (UnivariateML.NIGCollapse.density (1/r) (1/r-T) (sqrt (H*r)) (x-m))

theorem exact_cubic {h t R : ℝ} (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) :
    ∃ ε > 0, ∃ C > 0, ∀ a b c d s x : ℝ, |a| ≤ R → |b| ≤ R → |c| ≤ R → d ∈ Icc 0 R →
      0 ≤ s → 0 < x → 0 < h+a*s → 0 < t+b*s → (t+b*s)*(d*s) < 2 →
      2*R*s ≤ x → weight x ^ 2*s ≤ ε →
      |logModel (h+a*s) (t+b*s) (c*s) (d*s) x - approxLog h t a b c d s x| ≤
        C*weight x^7*s^3 := by
  obtain ⟨ε,hε,C,hC,hu⟩ := smooth_cubic (R:=R) hh ht
  refine ⟨ε,hε,C+8*R^3,by positivity,?_⟩
  intro a b c d s x ha hb hc hd hs hx hH hT htr hsafe hs'
  have hshift : x / 2 ≤ x-c*s := by
    linarith only [hsafe,mul_le_mul_of_nonneg_right (abs_le.mp hc).2 hs]
  have hy := lt_of_lt_of_le (half_pos hx) hshift
  have hry : d*s ≤ x-c*s := by
    linarith only [hsafe,hshift,mul_le_mul_of_nonneg_right hd.2 hs]
  have he : |logModel (h+a*s) (t+b*s) (c*s) (d*s) x - smoothJoint h t a b c d s x| ≤
      8*R^3 * weight x^7*s^3 := by
    have hw : 1 ≤ weight x := le_add_of_nonneg_right (inv_nonneg.mpr hx.le)
    have hw0 := zero_lt_one.trans_le hw
    unfold logModel smoothJoint
    rcases (mul_nonneg hd.1 hs).eq_or_lt with hr | hr
    · rw [←hr,ite_eq_left rfl,smooth_eq hH hy le_rfl,smooth_zero hH hT hy]
      simp only [sq,mul_zero,zero_div,sub_zero,sub_self,abs_zero]
      positivity
    rw [ite_eq_right hr.ne']
    refine (second_order_error hH hT hr hy htr hry).trans ?_
    have hweight : (x⁻¹)^3 ≤ weight x^7 :=
      (pow_le_pow_left₀ (inv_nonneg.mpr hx.le) (le_add_of_nonneg_left zero_le_one) 3).trans
        (pow_le_pow_right₀ hw (by decide : 3 ≤ 7))
    calc
      _ ≤ (R*s)^3/(x/2)^3 := by gcongr; exact hd.2
      _ = 8*R^3*(x⁻¹)^3*s^3 := by field_simp; ring
      _ ≤ _ := by gcongr
  exact (abs_sub_le _ _ _).trans
    ((add_le_add he (hu a b c d s x ha hb hc hd hs hx hH hy hs')).trans_eq
    (by ring))

end Asymptotics.NIGIGExpansion
