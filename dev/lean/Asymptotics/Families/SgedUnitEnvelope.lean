module
public import Asymptotics.Families.PowerLipschitz
public import Asymptotics.Families.SgedPositiveReportedChart
import Mathlib.Analysis.Calculus.ContDiff.WithLp
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal Matrix ContDiff
namespace Asymptotics.SgedSubunit
open SgedKernel (Parameter law width logDensity)
local notation "V" => EuclideanSpace ℝ (Fin 4)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

theorem unitChart_contDiffAt {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈unitOpen) :
    ContDiffAt ℝ 2 (unitChart p) u := by
  have hc (i : Fin 4) : ContDiffAt ℝ 2 (fun q : V ↦ q i) u := contDiffAt_piLp_apply 2
  have hv := (contDiffAt_const (c := (-1:ℝ))).div (hc 3) hu.2.2.ne'
  exact (hc 3).prodMk ((hc 0).prodMk
    ((contDiffAt_const.mul ((hc 1).rpow hv hu.1.ne')).prodMk
      (contDiffAt_const.mul ((hc 2).rpow hv hu.2.1.ne'))))

theorem unitNormalizer_contDiffAt {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈unitOpen) :
    ContDiffAt ℝ 2 (unitNormalizer p) u := by
  have hW : ContDiffAt ℝ 2 (fun u ↦ width (unitChart p u)) u :=
    (contDiff_fst.add contDiff_snd : ContDiff ℝ 2 (fun z : ℝ×ℝ ↦ z.1+z.2)).contDiffAt.comp u
      (unitChart_contDiffAt hp hu).snd.snd
  have hG : ContDiffAt ℝ 2 (fun u : V ↦ 1+1/u 3) u :=
    contDiffAt_const.add (contDiffAt_const.div (contDiffAt_piLp_apply 2) hu.2.2.ne')
  exact (hW.log (width_pos (unitChart_mem hp hu)).ne').neg.sub
    (((SgedRegular.gamma_contDiffAt (show 0<1+1/u 3 by positivity [hu.2.2])).comp (g := Real.Gamma) u hG).log
      (show Real.Gamma (1+1/u 3) ≠ 0 from (Gamma_pos_of_pos (show 0<1+1/u 3 by positivity [hu.2.2])).ne'))

theorem unitNormalizer_local_lip {p : Parameter} (hp : p∈domain) :
    ∃ r>0, r≤1/2 ∧ Metric.closedBall (unitTruth p) r⊆unitOpen ∧
      ∃ M≥1, ∀ u v, u∈Metric.closedBall (unitTruth p) r → v∈Metric.closedBall (unitTruth p) r →
        |unitNormalizer p u-unitNormalizer p v|≤M*‖u-v‖ := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (unitOpen_open.mem_nhds (unitTruth_mem p))
  let δ := min (r/2) (1/2)
  have hδ : 0<δ := lt_min (half_pos hr) (by norm_num)
  have hb : Metric.closedBall (unitTruth p) δ⊆unitOpen :=
    (Metric.closedBall_subset_ball ((min_le_left _ _).trans_lt (by linarith))).trans hsub
  have hcont : ContinuousOn (fderiv ℝ (unitNormalizer p)) (Metric.closedBall (unitTruth p) δ) :=
    fun u hu ↦ ((unitNormalizer_contDiffAt hp (hb hu)).continuousAt_fderiv (by norm_num)).continuousWithinAt
  obtain ⟨M,hM⟩ := ((isCompact_closedBall (unitTruth p) δ).image_of_continuousOn hcont).isBounded.exists_norm_le
  refine ⟨δ,hδ,min_le_right _ _,hb,|M|+1,by linarith [abs_nonneg M],?_⟩
  intro u v hu hv
  have h := (convex_closedBall (unitTruth p) δ).norm_image_sub_le_of_norm_hasFDerivWithin_le (C := |M|+1)
    (fun z hz ↦ ((unitNormalizer_contDiffAt hp (hb hz)).differentiableAt (by norm_num)).hasFDerivAt.hasFDerivWithinAt)
    (fun z hz ↦ (hM _ ⟨z,hz,rfl⟩).trans (by linarith [le_abs_self M])) hv hu
  simpa [Real.norm_eq_abs] using h

theorem coord_diff (u v : V) (i : Fin 4) : |u i-v i|≤‖u-v‖ := by
  simpa [PiLp.sub_apply,Real.norm_eq_abs] using PiLp.norm_apply_le (u-v) i

theorem side_loss_lip {p : Parameter} (hp : p∈domain) {r : ℝ} (hr : r≤1/2)
    (left : Bool) (x : ℝ) {u v : V}
    (hu : u∈Metric.closedBall (unitTruth p) r) (hv : v∈Metric.closedBall (unitTruth p) r)
    (huD : u∈unitDomain) (hvD : v∈unitDomain) :
    let w := if left then p.2.2.1 else p.2.2.2
    let i : Fin 4 := if left then 1 else 2
    let z (q : V) := max (if left then q 0-x else x-q 0) 0/w
    let C := 1+(2+|p.2.1|)/w
    |u i*(z u)^(u 3)-v i*(z v)^(v 3)|≤
      (4*(1+C)/w+2*(1+C^3)+C^2)*(1+|x|)^3*‖u-v‖ := by
  dsimp only
  let w := if left then p.2.2.1 else p.2.2.2
  let i : Fin 4 := if left then 1 else 2
  let z (q : V) := max (if left then q 0-x else x-q 0) 0/w
  let C := 1+(2+|p.2.1|)/w
  let X := 1+|x|
  let A := C*X
  have hw : 0<w := by cases left <;> simp [w,hp.2.1,hp.2.2]
  have hC : 1≤C := by dsimp [C]; linarith [div_nonneg (show 0≤2+|p.2.1| by positivity) hw.le]
  have hX : 1≤X := by dsimp [X]; linarith [abs_nonneg x]
  have hA : 1≤A := by dsimp [A]; nlinarith
  have hcoord (q : V) (hq : q∈Metric.closedBall (unitTruth p) r) (j : Fin 4) :
      |q j-unitTruth p j|≤1/2 := by
    apply (coord_diff _ _ _).trans
    simpa [dist_eq_norm] using (Metric.mem_closedBall.mp hq).trans hr
  have hzbound (q : V) (hq : q∈Metric.closedBall (unitTruth p) r) : z q∈Icc 0 A := by
    have hq0 := abs_le.mp (hcoord q hq 0)
    change -(1/2:ℝ)≤q 0-p.2.1 ∧ q 0-p.2.1≤1/2 at hq0
    have hpX : (2+|p.2.1|)*X≥2+|p.2.1|+|x| := by
      dsimp [X]
      nlinarith [mul_nonneg (abs_nonneg p.2.1) (abs_nonneg x),abs_nonneg x]
    have hb : max (if left then q 0-x else x-q 0) 0≤(2+|p.2.1|)*X := by
      apply max_le
      · cases left <;> simp only [ite_true,Bool.false_eq_true,ite_false]
        · linarith [le_abs_self x,neg_abs_le p.2.1,hq0.1,hpX]
        · linarith [neg_abs_le x,le_abs_self p.2.1,hq0.2,hpX]
      · positivity
    refine ⟨div_nonneg (le_max_right _ _) hw.le,?_⟩
    apply (div_le_iff₀ hw).mpr
    dsimp [A,C]
    have he : (1+(2+|p.2.1|)/w)*X*w = w*X+(2+|p.2.1|)*X := by field_simp [hw.ne']
    rw [he]
    linarith [mul_nonneg hw.le (zero_le_one.trans hX)]
  have hzi : |z u-z v|≤‖u-v‖/w := by
    dsimp [z]; rw [← sub_div,abs_div,abs_of_pos hw]
    apply div_le_div_of_nonneg_right _ hw.le
    refine (abs_max_sub_max_le_abs _ _ _).trans ?_
    cases left <;> simp only [ite_true,Bool.false_eq_true,ite_false]
    · rw [show x-u 0-(x-v 0)= -(u 0-v 0) by ring,abs_neg]
      exact coord_diff _ _ _
    · rw [show u 0-x-(v 0-x)=u 0-v 0 by ring]
      exact coord_diff _ _ _
  have hvU : u 3∈Icc 1 2 := ⟨huD.2.2,by have h:=abs_le.mp (hcoord u hu 3); have hh : u 3-1≤1/2 := h.2; linarith⟩
  have hvV : v 3∈Icc 1 2 := ⟨hvD.2.2,by have h:=abs_le.mp (hcoord v hv 3); have hh : v 3-1≤1/2 := h.2; linarith⟩
  have hrate : |u i|≤2 := by
    have h := abs_le.mp (hcoord u hu i)
    have he : unitTruth p i=1 := by cases left <;> rfl
    rw [he] at h
    exact abs_le.mpr ⟨by linarith [h.1],by linarith [h.2]⟩
  have hpow : (z v)^(v 3)≤A^2 := by
    by_cases hz : z v≤1
    · exact (rpow_le_one (hzbound v hv).1 hz (zero_le_one.trans hvV.1)).trans (one_le_pow₀ hA)
    · have h := rpow_le_rpow_of_exponent_le (le_of_not_ge hz) hvV.2
      rw [show (2:ℝ)=(2:ℕ) by norm_num,rpow_natCast] at h
      exact h.trans (pow_le_pow_left₀ (hzbound v hv).1 (hzbound v hv).2 2)
  have hdiff := rpow_lip_pair (hzbound u hu) (hzbound v hv) hvU hvV
  change |u i*(z u)^(u 3)-v i*(z v)^(v 3)|≤_
  rw [show u i*(z u)^(u 3)-v i*(z v)^(v 3)=u i*((z u)^(u 3)-(z v)^(v 3))+(u i-v i)*(z v)^(v 3) by ring]
  calc
    _ ≤ |u i| * |(z u)^(u 3)-(z v)^(v 3)| + |u i-v i| * (z v)^(v 3) := by
      simpa only [abs_mul,abs_of_nonneg (rpow_nonneg (hzbound v hv).1 _)] using abs_add_le (u i*((z u)^(u 3)-(z v)^(v 3))) ((u i-v i)*(z v)^(v 3))
    _ ≤ 2*(2*(1+A)*(‖u-v‖/w)+(1+A^3)*‖u-v‖)+‖u-v‖*A^2 := by
      apply add_le_add (mul_le_mul hrate _ (abs_nonneg _) (by norm_num))
        (mul_le_mul (coord_diff _ _ _) hpow (rpow_nonneg (hzbound v hv).1 _) (norm_nonneg _))
      refine hdiff.trans ?_
      gcongr
      exact coord_diff _ _ _
    _ ≤ (4*(1+C)/w+2*(1+C^3)+C^2)*X^3*‖u-v‖ := by
      have hn := norm_nonneg (u-v)
      have h1 : 1+A≤(1+C)*X^3 := by
        dsimp [A]
        have hXX : X≤X^3 := by nlinarith [mul_nonneg (sub_nonneg.mpr hX) (sq_nonneg X)]
        have hX3 := one_le_pow₀ hX (n := 3)
        nlinarith [mul_nonneg (show 0≤C by linarith) (sub_nonneg.mpr hXX)]
      have h2 : 1+A^3≤(1+C^3)*X^3 := by rw [show A^3=C^3*X^3 by simp [A,mul_pow]]; nlinarith [one_le_pow₀ hX (n := 3)]
      have h3 : A^2≤C^2*X^3 := by
        rw [show A^2=C^2*X^2 by simp [A,mul_pow]]
        gcongr
        nlinarith [mul_nonneg (sub_nonneg.mpr hX) (sq_nonneg X)]
      calc
        _ ≤ 2*(2*((1+C)*X^3)*(‖u-v‖/w)+((1+C^3)*X^3)*‖u-v‖)+‖u-v‖*(C^2*X^3) := by gcongr
        _ = _ := by ring
end Asymptotics.SgedSubunit
end
