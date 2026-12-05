module

public import Asymptotics.Families.TwoPieceStudentNormalLocal
public import Asymptotics.Families.TwoPieceStudentNormalInformation
public import Asymptotics.Families.TwoPieceStudentLocal
public import Asymptotics.Families.RelativeScoreLLN
import all Asymptotics.Face.StudentTUnconditional
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.TwoPieceStudentNormalEnvelope

open TwoPieceStudentRegular (chartDomain smooth_bounds)
local notation "V" => TwoPieceStudentRegular.V
open TwoPieceStudentNormalScore (widthDomain widthDomain_open width_mem side_pos)
open TwoPieceStudentNormalLocal (normalizedParam normalizedParam_truth normalizedParam_smooth normalized_gradient sideGrad gradient sideGrad_normal sideGrad_at_join)
open Face.StudentT (gradientCoord)

theorem normalCoordinate_radial {p : V} (hp : p∈TwoPieceStudentRegular.chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (j : Fin 3) :
    ∃ r>0, ∃ C>0, ∃ k : ℕ, ∀ (x : ℝ) (q : V), q∈TwoPieceStudentRegular.chartDomain → ‖q-p‖≤r →
      let y := (x-p 0)/p i
      |gradientCoord y 0 j|≤C*(1+|x|)^k ∧
      |gradientCoord y (normalizedParam p i q) j-gradientCoord y 0 j|
        ≤C*(1+|x|)^k*‖q-p‖ := by
  obtain ⟨R,hR,hball⟩ := Metric.mem_nhds_iff.mp (widthDomain_open.mem_nhds (width_mem hp))
  let K := Metric.closedBall p (R/2)
  have hK : K⊆widthDomain := fun q hq ↦ hball (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  obtain ⟨B,hB,_,hLip⟩ := TwoPieceStudentRegular.smooth_bounds widthDomain_open (isCompact_closedBall p (R/2))
    hK (convex_closedBall p _) ((normalizedParam_smooth (width_mem hp) i hi).of_le (by norm_num))
  obtain ⟨A,hA,k,hgrad⟩ := Face.StudentT.radial_grad j
  let M := (1+|p 0|)/(p i)
  have hMi : 0<M := div_pos (by positivity) (side_pos (width_mem hp) i hi)
  let r := min (R/2) B⁻¹
  refine ⟨r,lt_min (by positivity) (inv_pos.mpr hB),
    (A+1)*(1+M^2)^k*(B+1),by positivity,2*k,?_⟩
  intro x q hq hdist
  dsimp only
  have hqK : q∈K := Metric.mem_closedBall.mpr (by
    rw [dist_eq_norm]; exact hdist.trans (min_le_left _ _))
  have hpK : p∈K := Metric.mem_closedBall_self (by positivity)
  have hφ := hLip q p hqK hpK
  rw [normalizedParam_truth (width_mem hp) ht i hi,sub_zero] at hφ
  have hφ1 : ‖normalizedParam p i q‖≤1 := hφ.trans (by
    have hh := mul_le_mul_of_nonneg_left (hdist.trans (min_le_right _ _)) hB.le
    rwa [mul_inv_cancel₀ hB.ne'] at hh)
  have hdom : normalizedParam p i q∈Face.StudentT.domain :=
    ⟨hq.2.2.1,hq.2.2.2.trans (by norm_num)⟩
  have hy : |(x-p 0)/p i|≤M*(1+|x|) := by
    rw [abs_div,abs_of_pos (side_pos (width_mem hp) i hi)]
    apply (div_le_iff₀ (side_pos (width_mem hp) i hi)).2
    dsimp [M]
    rw [div_eq_mul_inv]
    have hh := abs_sub x (p 0)
    have hs := side_pos (width_mem hp) i hi
    field_simp [hs.ne']
    nlinarith [mul_nonneg (abs_nonneg x) (abs_nonneg (p 0))]
  have hy2 := pow_le_pow_left₀ (abs_nonneg _) hy 2
  rw [sq_abs,mul_pow] at hy2
  have hbase : 1+((x-p 0)/p i)^2≤(1+M^2)*(1+|x|)^2 := by
    nlinarith only [hy2,sq_nonneg (|x|),abs_nonneg x]
  have hpow := pow_le_pow_left₀ (show 0≤1+((x-p 0)/p i)^2 by positivity) hbase k
  rw [mul_pow,← pow_mul] at hpow
  have hh := hgrad ((x-p 0)/p i) (normalizedParam p i q) hdom hφ1
  have hA' := mul_le_mul_of_nonneg_left hpow hA
  have hB' := mul_le_mul_of_nonneg_left hφ (mul_nonneg hA (by positivity : 0≤(1+((x-p 0)/p i)^2)^k))
  constructor
  · refine hh.1.trans (hA'.trans ?_)
    have hW : 0≤(1+M^2)^k*(1+|x|)^(2*k) := by positivity
    nlinarith only [mul_nonneg hW hB.le, mul_nonneg (mul_nonneg hA hW) hB.le,hW]
  · refine hh.2.trans (hB'.trans ?_)
    have h := mul_le_mul_of_nonneg_right hA' (mul_nonneg hB.le (norm_nonneg (q-p)))
    refine (show A*(1+((x-p 0)/p i)^2)^k*(B*‖q-p‖) ≤ _ from ?_)
    calc
      _ ≤ A*((1+M^2)^k*(1+|x|)^(2*k))*(B*‖q-p‖) := h
      _ ≤ _ := ?_
    have hW : 0≤(1+M^2)^k*(1+|x|)^(2*k)*‖q-p‖ := by positivity
    nlinarith only [mul_nonneg hW hB.le, mul_nonneg hA hW,hW]


/-- Polynomial radial envelope, with a common feasible radius for the two
parts of the estimate. -/
def Bound (p : V) (f : ℝ → V → ℝ) : Prop :=
  ∃ r>0, ∃ C>0, ∃ k : ℕ, ∀ x q, q∈chartDomain → ‖q-p‖≤r →
    |f x p|≤C*(1+|x|)^k ∧ |f x q-f x p|≤C*(1+|x|)^k*‖q-p‖

theorem Bound.add {p : V} {f g : ℝ → V → ℝ} (hf : Bound p f) (hg : Bound p g) :
    Bound p (fun x q ↦ f x q+g x q) := by
  obtain ⟨r,hr,C,hC,k,hf⟩ := hf
  obtain ⟨s,hs,D,hD,l,hg⟩ := hg
  refine ⟨min r s,lt_min hr hs,C+D,by positivity,k+l,fun x q hq hdist ↦ ?_⟩
  have a := hf x q hq (hdist.trans (min_le_left _ _))
  have b := hg x q hq (hdist.trans (min_le_right _ _))
  have hw : 1≤1+|x| := by linarith [abs_nonneg x]
  have hk := mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hw (show k≤k+l by omega)) hC.le
  have hl := mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hw (show l≤k+l by omega)) hD.le
  constructor
  · exact (abs_add_le _ _).trans (by nlinarith only [a.1,b.1,hk,hl])
  · rw [show f x q+g x q-(f x p+g x p)=(f x q-f x p)+(g x q-g x p) by ring]
    have h1 := mul_le_mul_of_nonneg_right hk (norm_nonneg (q-p))
    have h2 := mul_le_mul_of_nonneg_right hl (norm_nonneg (q-p))
    exact (abs_add_le _ _).trans (by nlinarith only [a.2,b.2,h1,h2])

theorem Bound.neg {p : V} {f : ℝ → V → ℝ} (hf : Bound p f) :
    Bound p (fun x q ↦ -f x q) := by
  obtain ⟨r,hr,C,hC,k,hf⟩ := hf
  exact ⟨r,hr,C,hC,k,fun x q hq hd ↦ by
    simpa only [abs_neg,neg_sub_neg,abs_sub_comm] using hf x q hq hd⟩

theorem Bound.sub {p : V} {f g : ℝ → V → ℝ} (hf : Bound p f) (hg : Bound p g) :
    Bound p (fun x q ↦ f x q-g x q) := by
  simpa only [sub_eq_add_neg] using hf.add hg.neg

theorem Bound.mul {p : V} {f g : ℝ → V → ℝ} (hf : Bound p f) (hg : Bound p g) :
    Bound p (fun x q ↦ f x q*g x q) := by
  obtain ⟨r,hr,C,hC,k,hf⟩ := hf
  obtain ⟨s,hs,D,hD,l,hg⟩ := hg
  refine ⟨min (min r s) 1,lt_min (lt_min hr hs) zero_lt_one,3*C*D,by positivity,k+l,fun x q hq hd ↦ ?_⟩
  have a := hf x q hq (hd.trans ((min_le_left _ _).trans (min_le_left _ _)))
  have b := hg x q hq (hd.trans ((min_le_left _ _).trans (min_le_right _ _)))
  let A := C*(1+|x|)^k
  let B := D*(1+|x|)^l
  have hA : 0≤A := by dsimp [A]; positivity
  have hB : 0≤B := by dsimp [B]; positivity
  have hgp : |g x q|≤2*B := by
    have h := abs_add_le (g x q-g x p) (g x p)
    rw [sub_add_cancel] at h
    exact h.trans (by nlinarith only [b.1,b.2,mul_le_mul_of_nonneg_left (hd.trans (min_le_right _ _)) hB])
  have he : 3*C*D*(1+|x|)^(k+l)=3*A*B := by dsimp [A,B]; rw [pow_add]; ring
  rw [he]
  constructor
  · rw [abs_mul]
    exact (mul_le_mul a.1 b.1 (abs_nonneg _) hA).trans (by nlinarith [mul_nonneg hA hB])
  · rw [show f x q*g x q-f x p*g x p=(f x q-f x p)*g x q+f x p*(g x q-g x p) by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul]
    have h1 := mul_le_mul a.2 hgp (abs_nonneg _) (mul_nonneg hA (norm_nonneg _))
    have h2 := mul_le_mul a.1 b.2 (abs_nonneg _) hA
    nlinarith only [h1,h2]

theorem Bound.smooth {p : V} (hp : p∈widthDomain) {f : V → ℝ}
    (hf : ContDiffOn ℝ 1 f widthDomain) : Bound p (fun _ q ↦ f q) := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (widthDomain_open.mem_nhds hp)
  let K := Metric.closedBall p (r/2)
  have hK : K⊆widthDomain := fun q hq ↦ hsub (Metric.mem_ball.mpr
    ((Metric.mem_closedBall.mp hq).trans_lt (by linarith)))
  obtain ⟨C,hC,hb,hl⟩ := TwoPieceStudentRegular.smooth_bounds widthDomain_open
    (isCompact_closedBall p (r/2)) hK (convex_closedBall p _) hf
  refine ⟨r/2,by positivity,C,hC,0,fun x q hq hd ↦ ?_⟩
  have hpK : p∈K := Metric.mem_closedBall_self (by positivity)
  have hqK : q∈K := Metric.mem_closedBall.mpr (by rwa [dist_eq_norm])
  simpa only [pow_zero,mul_one,← Real.norm_eq_abs] using And.intro (hb p hpK) (hl q p hqK hpK)

theorem normal_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (j : Fin 3) :
    Bound p (fun x q ↦ gradientCoord ((x-p 0)/p i) (normalizedParam p i q) j) := by
  obtain ⟨r,hr,C,hC,k,h⟩ := normalCoordinate_radial hp ht i hi j
  refine ⟨r,hr,C,hC,k,fun x q hq hd ↦ ?_⟩
  simpa only [normalizedParam_truth (width_mem hp) ht i hi] using h x q hq hd

theorem side_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (j : Fin 4) :
    Bound p (fun x q ↦ sideGrad i x q j) := by
  have h (j : Fin 4) : ContDiff ℝ 1 (fun q : V ↦ q j) :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) j).contDiff
  have hInv : Bound p (fun _ q ↦ (q i)⁻¹) :=
    Bound.smooth (width_mem hp) ((h i).contDiffOn.inv (fun q hq ↦ (side_pos hq i hi).ne'))
  have hWidth : Bound p (fun _ q ↦ (q 1+q 2)⁻¹) :=
    Bound.smooth (width_mem hp) (((h 1).add (h 2)).contDiffOn.inv (fun q hq ↦ (add_pos hq.1 hq.2).ne'))
  have hOne : Bound p (fun _ _ ↦ 1) := Bound.smooth (width_mem hp) contDiffOn_const
  have hZero : Bound p (fun _ _ ↦ 0) := Bound.smooth (width_mem hp) contDiffOn_const
  have hConst : Bound p (fun _ _ ↦ (p i)⁻¹) := Bound.smooth (width_mem hp) contDiffOn_const
  let f (j : Fin 3) (x : ℝ) (q : V) := gradientCoord ((x-p 0)/p i) (normalizedParam p i q) j
  have hf (j : Fin 3) : Bound p (f j) := normal_bound hp ht i hi j
  have congrB {g g' : ℝ → V → ℝ} (hb : Bound p g)
      (he : ∀ x q, q∈chartDomain → g x q=g' x q) : Bound p g' := by
    obtain ⟨r,hr,C,hC,k,hb⟩ := hb
    exact ⟨r,hr,C,hC,k,fun x q hq hd ↦ by rw [← he x q hq,← he x p hp]; exact hb x q hq hd⟩
  fin_cases j
  · apply congrB ((hf 0).mul hConst)
    intro x q hq
    have hg := (normalized_gradient (width_mem hp) (width_mem hq) i hi x).1
    simp [f,sideGrad,hg,div_eq_mul_inv]
  · by_cases hi1 : i=1
    · apply congrB ((((hf 1).add hOne).mul hInv).sub hWidth)
      intro x q hq
      have hg := (normalized_gradient (width_mem hp) (width_mem hq) i hi x).2.1
      rw [hi1] at hg
      simp [f,sideGrad,hg,hi1,div_eq_mul_inv]
    · apply congrB (hZero.sub hWidth)
      intro x q hq
      simp [sideGrad,hi1,div_eq_mul_inv]
  · by_cases hi2 : i=2
    · apply congrB ((((hf 1).add hOne).mul hInv).sub hWidth)
      intro x q hq
      have hg := (normalized_gradient (width_mem hp) (width_mem hq) i hi x).2.1
      rw [hi2] at hg
      simp [f,sideGrad,hg,hi2,div_eq_mul_inv]
    · apply congrB (hZero.sub hWidth)
      intro x q hq
      simp [sideGrad,hi2,div_eq_mul_inv]
  · apply congrB (hf 2)
    intro x q hq
    have hg := (normalized_gradient (width_mem hp) (width_mem hq) i hi x).2.2
    simp [f,sideGrad,hg]


theorem side_observation_smooth {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (j : Fin 4) :
    ContDiff ℝ 1 (fun x : ℝ ↦ sideGrad i x p j) := by
  simp_rw [sideGrad_normal hp ht i hi]
  have hz : ContDiff ℝ 1 (fun x : ℝ ↦ (x-p 0)/p i) :=
    (contDiff_id.sub contDiff_const).div_const _
  fin_cases j
  · exact hz.div_const _
  · by_cases h : i=1
    · simpa [TwoPieceStudentNormalScore.sideScore,h] using
        ((hz.pow 2).div_const (p i)).sub (contDiff_const (c:=1/(p 1+p 2)))
    · simpa [TwoPieceStudentNormalScore.sideScore,h] using
        (contDiff_const (c:= -(1/(p 1+p 2))) : ContDiff ℝ 1 (fun _ : ℝ ↦ _))
  · by_cases h : i=2
    · simpa [TwoPieceStudentNormalScore.sideScore,h] using
        ((hz.pow 2).div_const (p i)).sub (contDiff_const (c:=1/(p 1+p 2)))
    · simpa [TwoPieceStudentNormalScore.sideScore,h] using
        (contDiff_const (c:= -(1/(p 1+p 2))) : ContDiff ℝ 1 (fun _ : ℝ ↦ _))
  · exact (((hz.pow 4).sub (contDiff_const.mul (hz.pow 2))).sub contDiff_const).div_const _

theorem side_observation_lip {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (i : Fin 4) (hi : i=1 ∨ i=2) (j : Fin 4) :
    ∃ C>0, ∀ x : ℝ, |x-p 0|≤1 →
      |sideGrad i x p j-sideGrad i (p 0) p j|≤C*|x-p 0| := by
  let f := fun x : ℝ ↦ sideGrad i x p j
  have hf : ContDiff ℝ 1 f := side_observation_smooth hp ht i hi j
  let K := Metric.closedBall (p 0) 1
  obtain ⟨B,hB⟩ := ((isCompact_closedBall (p 0) 1).image
    (hf.continuous_fderiv (by norm_num))).isBounded.exists_norm_le
  refine ⟨|B|+1,by positivity,fun x hx ↦ ?_⟩
  have hxp : x∈K := Metric.mem_closedBall.mpr (by simpa [Real.dist_eq] using hx)
  have hpp : p 0∈K := Metric.mem_closedBall_self zero_le_one
  have hh := Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le (𝕜:=ℝ)
    (f:=f) (f':=fderiv ℝ f) (C:=|B|+1)
    (fun y _ ↦ (hf.differentiable (by norm_num) y).hasFDerivAt.hasFDerivWithinAt)
    (fun y hy ↦ (hB _ (mem_image_of_mem _ hy)).trans (by linarith [le_abs_self B]))
    (convex_closedBall (p 0) 1) hpp hxp
  simpa only [Real.norm_eq_abs,f] using hh

theorem gradient_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j : Fin 4) :
    Bound p (fun x q ↦ gradient x q j) := by
  obtain ⟨r,hr,A,hA,k,ha⟩ := side_bound hp ht 1 (Or.inl rfl) j
  obtain ⟨s,hs,B,hB,l,hb⟩ := side_bound hp ht 2 (Or.inr rfl) j
  obtain ⟨C,hC,hc⟩ := side_observation_lip hp ht 1 (Or.inl rfl) j
  obtain ⟨D,hD,hd⟩ := side_observation_lip hp ht 2 (Or.inr rfl) j
  refine ⟨min (min r s) 1,lt_min (lt_min hr hs) zero_lt_one,A+B+C+D,by positivity,k+l,?_⟩
  intro x q hq hdist
  have a := ha x q hq (hdist.trans ((min_le_left _ _).trans (min_le_left _ _)))
  have b := hb x q hq (hdist.trans ((min_le_left _ _).trans (min_le_right _ _)))
  dsimp only at a b ⊢
  have hw : 1≤1+|x| := by linarith [abs_nonneg x]
  let W := (1+|x|)^(k+l)
  have hW : 1≤W := one_le_pow₀ hw
  have hAk := mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hw (show k≤k+l by omega)) hA.le
  have hBl := mul_le_mul_of_nonneg_left (pow_le_pow_right₀ hw (show l≤k+l by omega)) hB.le
  have hA' : A*(1+|x|)^k≤A*W := hAk
  have hB' : B*(1+|x|)^l≤B*W := hBl
  have h1 := mul_le_mul_of_nonneg_right hA' (norm_nonneg (q-p))
  have h2 := mul_le_mul_of_nonneg_right hB' (norm_nonneg (q-p))
  have hC' : C≤C*W := by nlinarith only [mul_le_mul_of_nonneg_left hW hC.le]
  have hD' : D≤D*W := by nlinarith only [mul_le_mul_of_nonneg_left hW hD.le]
  have hE : (C+D)*‖q-p‖≤(C+D)*W*‖q-p‖ :=
    mul_le_mul_of_nonneg_right (by nlinarith only [hC',hD']) (norm_nonneg _)
  have cross (hx : |x-p 0|≤‖q-p‖) :
      |sideGrad 1 x p j-sideGrad 2 x p j|≤(C+D)*‖q-p‖ := by
    have hx1 := hx.trans (hdist.trans (min_le_right _ _))
    have hjoin := congrArg (fun v : V ↦ v j) (sideGrad_at_join hp)
    have he : sideGrad 1 x p j-sideGrad 2 x p j =
        (sideGrad 1 x p j-sideGrad 1 (p 0) p j)-(sideGrad 2 x p j-sideGrad 2 (p 0) p j) := by
      change sideGrad 1 (p 0) p j=sideGrad 2 (p 0) p j at hjoin
      rw [hjoin]; ring
    rw [he]
    have hcx := hc x hx1
    have hdx := hd x hx1
    have hcm := mul_le_mul_of_nonneg_left hx hC.le
    have hdm := mul_le_mul_of_nonneg_left hx hD.le
    exact (abs_sub _ _).trans (by nlinarith only [hcx,hdx,hcm,hdm])
  have hxcoord : |q 0-p 0|≤‖q-p‖ := PiLp.norm_apply_le (q-p) 0
  have hnon : 0≤W*‖q-p‖ := mul_nonneg (zero_le_one.trans hW) (norm_nonneg _)
  constructor
  · unfold gradient
    split
    · exact a.1.trans (by change _≤(A+B+C+D)*W; nlinarith only [hA',mul_nonneg hB.le (zero_le_one.trans hW),mul_nonneg hC.le (zero_le_one.trans hW),mul_nonneg hD.le (zero_le_one.trans hW)])
    · exact b.1.trans (by change _≤(A+B+C+D)*W; nlinarith only [hB',mul_nonneg hA.le (zero_le_one.trans hW),mul_nonneg hC.le (zero_le_one.trans hW),mul_nonneg hD.le (zero_le_one.trans hW)])
  · by_cases hqL : x<q 0 <;> by_cases hpL : x<p 0
    · rw [gradient,ite_eq_left hqL,gradient,ite_eq_left hpL]
      change _≤(A+B+C+D)*W*‖q-p‖
      exact a.2.trans (by nlinarith only [h1,mul_nonneg hB.le hnon,mul_nonneg hC.le hnon,mul_nonneg hD.le hnon])
    · rw [gradient,ite_eq_left hqL,gradient,ite_eq_right hpL]
      have hx : |x-p 0|≤‖q-p‖ := by
        rw [abs_of_nonneg (sub_nonneg.mpr (le_of_not_gt hpL))]
        exact (sub_le_sub_right hqL.le _).trans (le_abs_self _ |>.trans hxcoord)
      rw [show sideGrad 1 x q j-sideGrad 2 x p j=
        (sideGrad 1 x q j-sideGrad 1 x p j)+(sideGrad 1 x p j-sideGrad 2 x p j) by ring]
      change _≤(A+B+C+D)*W*‖q-p‖
      exact (abs_add_le _ _).trans (by nlinarith only [a.2,cross hx,h1,hE,mul_nonneg hB.le hnon])
    · rw [gradient,ite_eq_right hqL,gradient,ite_eq_left hpL]
      have hx : |x-p 0|≤‖q-p‖ := by
        rw [abs_of_nonpos (sub_nonpos.mpr hpL.le)]
        have h := neg_le_abs (q 0-p 0)
        linarith [le_of_not_gt hqL]
      rw [show sideGrad 2 x q j-sideGrad 1 x p j=
        (sideGrad 2 x q j-sideGrad 2 x p j)+(sideGrad 2 x p j-sideGrad 1 x p j) by ring]
      have hc' := cross hx
      rw [abs_sub_comm] at hc'
      change _≤(A+B+C+D)*W*‖q-p‖
      exact (abs_add_le _ _).trans (by nlinarith only [b.2,hc',h2,hE,mul_nonneg hA.le hnon])
    · rw [gradient,ite_eq_right hqL,gradient,ite_eq_right hpL]
      change _≤(A+B+C+D)*W*‖q-p‖
      exact b.2.trans (by nlinarith only [h2,mul_nonneg hA.le hnon,mul_nonneg hC.le hnon,mul_nonneg hD.le hnon])


theorem norm_le_sum (v : V) : ‖v‖≤∑ i : Fin 4, ‖v i‖ := by
  rw [Fin.sum_univ_four]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_four]
  nlinarith only [mul_nonneg (norm_nonneg (v 0)) (norm_nonneg (v 1)),
    mul_nonneg (norm_nonneg (v 0)) (norm_nonneg (v 2)),
    mul_nonneg (norm_nonneg (v 0)) (norm_nonneg (v 3)),
    mul_nonneg (norm_nonneg (v 1)) (norm_nonneg (v 2)),
    mul_nonneg (norm_nonneg (v 1)) (norm_nonneg (v 3)),
    mul_nonneg (norm_nonneg (v 2)) (norm_nonneg (v 3))]

/-- The radial score bound holds on the whole feasible ball, even when
the observation changes side. The envelope is integrable at the truth. -/
theorem integrable_gradient_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0) :
    ∃ r>0, ∃ e : ℝ → ℝ, Measurable e ∧ Integrable e (TwoPieceStudentFace.law p) ∧
      ∀ x q, q∈chartDomain → ‖q-p‖≤r →
        ‖gradient x q-gradient x p‖≤e x*‖q-p‖ := by
  have h (j : Fin 4) := gradient_bound hp ht j
  choose r hr C hC k hk using h
  let R := Finset.univ.inf' Finset.univ_nonempty r
  have hR : 0<R := (Finset.lt_inf'_iff _).mpr (fun j _ ↦ hr j)
  let e (x : ℝ) := ∑ j : Fin 4, C j*(1+|x|)^(k j)
  have he : Continuous e := continuous_finsetSum _ (fun j _ ↦ continuous_const.mul
    ((continuous_const.add continuous_abs).pow _))
  refine ⟨R,hR,e,he.measurable,?_,fun x q hq hd ↦ ?_⟩
  · exact integrable_finsetSum _ (fun j _ ↦
      (TwoPieceStudentNormalInformation.weight_integrable hp ht (k j)).const_mul (C j))
  · have hrad (j : Fin 4) : ‖q-p‖≤r j := hd.trans (Finset.inf'_le _ (Finset.mem_univ j))
    calc
      _ ≤ ∑ j : Fin 4, ‖(gradient x q-gradient x p) j‖ := norm_le_sum _
      _ ≤ ∑ j : Fin 4, C j*(1+|x|)^(k j)*‖q-p‖ := by
        apply Finset.sum_le_sum
        intro j _
        exact (hk j x q hq (hrad j)).2
      _ = _ := by dsimp [e]; rw [Finset.sum_mul]


open TwoPieceStudentRegular (sideParam side_mem)
open TwoPieceStudentNormalLocal (hessianRow hessianRow_deriv sideHessRow sideScaleRow widthRow normalizedRow)
open TwoPieceStudentFace (law)

theorem sideGrad_continuousOn (x : ℝ) (i : Fin 4) (hi : i=1 ∨ i=2) :
    ContinuousOn (sideGrad i x) chartDomain := by
  have hg (j : Fin 3) : ContinuousOn (fun q ↦ gradientCoord x (sideParam i q) j) chartDomain :=
    (Face.StudentT.gradient_continuousOn x j).comp
      (TwoPieceStudentRegular.sideParam_continuousOn i hi) (fun q hq ↦ side_mem hq i)
  have h (j : Fin 4) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  have hW : ContinuousOn (fun q : V ↦ 1/(q 1+q 2)) chartDomain :=
    continuousOn_const.div ((h 1).add (h 2)).continuousOn (fun q hq ↦ (add_pos hq.1 hq.2.1).ne')
  have hS : ContinuousOn (fun q : V ↦ (gradientCoord x (sideParam i q) 1+1)/q i) chartDomain :=
    ((hg 1).add continuousOn_const).div (h i).continuousOn (fun q hq ↦ (side_pos (width_mem hq) i hi).ne')
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp_continuousOn
  apply continuousOn_pi.mpr
  intro j
  fin_cases j
  · exact hg 0
  · by_cases h' : i=1
    · convert hS.sub hW using 1
      funext q
      simp [sideGrad,h',Pi.sub_apply]
    · simpa [sideGrad,h',Pi.neg_apply] using hW.neg
  · by_cases h' : i=2
    · convert hS.sub hW using 1
      funext q
      simp [sideGrad,h',Pi.sub_apply]
    · simpa [sideGrad,h',Pi.neg_apply] using hW.neg
  · exact hg 2

theorem gradient_continuousOn (x : ℝ) : ContinuousOn (gradient x) chartDomain := by
  let A := {q : V | x≤q 0}
  let B := {q : V | q 0≤x}
  have hA : IsClosed A := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 0)
  have hB : IsClosed B := isClosed_le (PiLp.continuous_apply 2 _ 0) continuous_const
  have hU : (chartDomain∩A)∪(chartDomain∩B)=chartDomain := by
    ext q
    constructor
    · rintro (⟨hq,_⟩|⟨hq,_⟩) <;> exact hq
    · intro hq
      exact (le_total x (q 0)).elim (fun h ↦ Or.inl ⟨hq,h⟩) (fun h ↦ Or.inr ⟨hq,h⟩)
  have hleft : ContinuousOn (gradient x) (chartDomain∩A) := by
    apply ((sideGrad_continuousOn x 1 (Or.inl rfl)).mono inter_subset_left).congr
    intro q hq
    rcases (show x≤q 0 from hq.2).eq_or_lt with he|he
    · rw [he,gradient,ite_eq_right (lt_irrefl _),sideGrad_at_join hq.1]
    · rw [gradient,ite_eq_left he]
  have hright : ContinuousOn (gradient x) (chartDomain∩B) :=
    ((sideGrad_continuousOn x 2 (Or.inr rfl)).mono inter_subset_left).congr
      (fun q hq ↦ by rw [gradient,ite_eq_right (not_lt_of_ge hq.2)])
  intro q hq
  by_cases hl : x<q 0
  · apply (sideGrad_continuousOn x 1 (Or.inl rfl) q hq).congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Ioi_mem_nhds hl)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [gradient,show x<u 0 from hu]
    · simp [gradient,hl]
  by_cases hr : q 0<x
  · apply (sideGrad_continuousOn x 2 (Or.inr rfl) q hq).congr_of_eventuallyEq
    · filter_upwards [((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 0).continuousAt.eventually
        (Iio_mem_nhds hr)).filter_mono (nhdsWithin_le_nhds (s:=chartDomain))] with u hu
      simp [gradient,not_lt_of_gt (show u 0<x from hu)]
    · simp [gradient,hl]
  have he : x=q 0 := le_antisymm (le_of_not_gt hr) (le_of_not_gt hl)
  rw [← hU,continuousWithinAt_union]
  exact ⟨hleft q ⟨hq,he.le⟩,hright q ⟨hq,he.ge⟩⟩

theorem sideGrad_observation_continuous {q : V} (hq : q∈chartDomain) (i : Fin 4) :
    Continuous (fun x ↦ sideGrad i x q) := by
  have hg (j : Fin 3) := Face.StudentT.gradient_observation_continuous (side_mem hq i) j
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro j
  fin_cases j
  · exact hg 0
  · by_cases h : i=1
    · convert (((hg 1).add (continuous_const (y:=(1:ℝ)))).div_const (q i)).sub (continuous_const (y:=1/(q 1+q 2))) using 1
      funext x
      simp [sideGrad,h,Pi.sub_apply]
    · simpa [sideGrad,h] using (continuous_const (y:= -(1/(q 1+q 2))) : Continuous (fun _ : ℝ ↦ _))
  · by_cases h : i=2
    · convert (((hg 1).add (continuous_const (y:=(1:ℝ)))).div_const (q i)).sub (continuous_const (y:=1/(q 1+q 2))) using 1
      funext x
      simp [sideGrad,h,Pi.sub_apply]
    · simpa [sideGrad,h] using (continuous_const (y:= -(1/(q 1+q 2))) : Continuous (fun _ : ℝ ↦ _))
  · exact hg 2

theorem gradient_measurable {q : V} (hq : q∈chartDomain) : Measurable (fun x ↦ gradient x q) :=
  ((sideGrad_observation_continuous hq 1).measurable).ite measurableSet_Iio
    (sideGrad_observation_continuous hq 2).measurable

theorem normalizedRow_continuous (p : V) (i : Fin 4) (j : Fin 3) :
    Continuous (fun x ↦ normalizedRow p i x j) := by
  unfold normalizedRow
  exact ((Face.StudentT.hessianRow_continuous j).comp
    ((continuous_id.sub continuous_const).div_const (p i))).clm_comp continuous_const

theorem sideHessRow_continuous (p : V) (i j : Fin 4) :
    Continuous (fun x ↦ sideHessRow p i x j) := by
  have hS : Continuous (fun x ↦ sideScaleRow p i x) := by
    unfold sideScaleRow
    exact ((continuous_const (y:=(p i)⁻¹)).smul (normalizedRow_continuous p i 1)).sub
      ((((continuous_id.sub continuous_const).div_const (p i)).pow 2).div_const _ |>.smul continuous_const)
  fin_cases j
  · exact (continuous_const (y:=(p i)⁻¹)).smul (normalizedRow_continuous p i 0)
  · by_cases h : i=1
    · convert hS.add (continuous_const (y:=widthRow p)) using 1
      funext x
      simp [sideHessRow,h,Pi.add_apply]
    · simp [sideHessRow,h]; exact continuous_const
  · by_cases h : i=2
    · convert hS.add (continuous_const (y:=widthRow p)) using 1
      funext x
      simp [sideHessRow,h,Pi.add_apply]
    · simp [sideHessRow,h]; exact continuous_const
  · exact normalizedRow_continuous p i 2

theorem hessianRow_measurable (p : V) (j : Fin 4) :
    Measurable (fun x ↦ hessianRow p x j) :=
  (sideHessRow_continuous p 1 j).measurable.ite measurableSet_Iio
    (sideHessRow_continuous p 2 j).measurable


theorem law_off_join {p : V} (hp : p∈chartDomain) : ∀ᵐ x ∂law p, x≠p 0 := by
  rw [ae_iff]
  simpa using (TwoPieceStudentFace.law_null_iff hp {p 0}).mpr (measure_singleton _)

theorem feasible_line {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (v : V) (hv : 0≤v 3) :
    ∀ᶠ t : ℝ in 𝓝[>] 0, p+t•v∈chartDomain := by
  have h₁ : Continuous (fun t : ℝ ↦ (p+t•v) 1) :=
    (PiLp.continuous_apply 2 _ 1).comp (continuous_const.add (continuous_id.smul continuous_const))
  have h₂ : Continuous (fun t : ℝ ↦ (p+t•v) 2) :=
    (PiLp.continuous_apply 2 _ 2).comp (continuous_const.add (continuous_id.smul continuous_const))
  have h₃ : Continuous (fun t : ℝ ↦ (p+t•v) 3) :=
    (PiLp.continuous_apply 2 _ 3).comp (continuous_const.add (continuous_id.smul continuous_const))
  have h1 := h₁.continuousAt.eventually (Ioi_mem_nhds (show 0<(p+(0:ℝ)•v) 1 by simpa using hp.1))
  have h2 := h₂.continuousAt.eventually (Ioi_mem_nhds (show 0<(p+(0:ℝ)•v) 2 by simpa using hp.2.1))
  have h3 := h₃.continuousAt.eventually (Iio_mem_nhds (show (p+(0:ℝ)•v) 3<1/2 by simp [ht]))
  filter_upwards [h1.filter_mono (nhdsWithin_le_nhds (s:=Ioi (0:ℝ))),
    h2.filter_mono (nhdsWithin_le_nhds (s:=Ioi (0:ℝ))),
    h3.filter_mono (nhdsWithin_le_nhds (s:=Ioi (0:ℝ))),
    self_mem_nhdsWithin] with t ha hb hc hd
  refine ⟨ha,hb,?_,hc.le⟩
  change 0≤p 3+t*v 3
  rw [ht,zero_add]
  exact mul_nonneg hd.le hv

theorem row_opNorm_bound {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    {r : ℝ} (hr : 0<r) {x : ℝ} (hx : x≠p 0) {e : ℝ}
    (he : ∀ q, q∈chartDomain → ‖q-p‖≤r → ‖gradient x q-gradient x p‖≤e*‖q-p‖)
    (j : Fin 4) :
    ‖hessianRow p x j‖≤max e 0 := by
  apply ContinuousLinearMap.opNorm_le_bound _ (le_max_right _ _)
  have hb (v : V) (hv : 0≤v 3) : ‖hessianRow p x j v‖≤max e 0*‖v‖ := by
    let f (t : ℝ) := gradient x (p+t•v) j
    have hl : HasDerivAt (fun t : ℝ ↦ p+t•v) v 0 := by
      simpa using ((hasDerivAt_id (0:ℝ)).smul_const v).const_add p
    have hrow := hessianRow_deriv hp ht x hx j
    have hrow' : HasFDerivAt (fun q ↦ gradient x q j) (hessianRow p x j) (p+(0:ℝ)•v) := by simpa using hrow
    have h := hrow'.comp_hasDerivAt 0 hl
    have h' : HasDerivAt f (hessianRow p x j v) 0 := by simpa [f,Function.comp_def] using h
    have hs := h'.tendsto_slope_zero_right.norm
    apply le_of_tendsto hs
    have hrad : ∀ᶠ t : ℝ in 𝓝[>] 0, ‖p+t•v-p‖≤r := by
      have hc : Continuous (fun t : ℝ ↦ ‖p+t•v-p‖) :=
        ((continuous_const.add (continuous_id.smul continuous_const)).sub continuous_const).norm
      exact (hc.continuousAt.eventually (Iio_mem_nhds (show ‖p+(0:ℝ)•v-p‖<r by simpa))).filter_mono
        (nhdsWithin_le_nhds (s:=Ioi (0:ℝ))) |>.mono (fun t h ↦ h.le)
    filter_upwards [feasible_line hp ht v hv,hrad,self_mem_nhdsWithin (s:=Ioi (0:ℝ))] with t hmem hrad hpos
    have hpos' : 0<t := hpos
    have hc := (PiLp.norm_apply_le (gradient x (p+t•v)-gradient x p) j).trans (he _ hmem hrad)
    have hc' : ‖f t-f 0‖≤e*(t*‖v‖) := by
      simpa [f,add_sub_cancel_left,norm_smul,Real.norm_of_nonneg hpos'.le] using hc
    rw [zero_add,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr hpos'.le)]
    calc
      _ ≤ t⁻¹*(e*(t*‖v‖)) := mul_le_mul_of_nonneg_left hc' (inv_nonneg.mpr hpos'.le)
      _ = e*‖v‖ := by field_simp [hpos'.ne']
      _ ≤ max e 0*‖v‖ := mul_le_mul_of_nonneg_right (le_max_left _ _) (norm_nonneg _)
  intro v
  by_cases hv : 0≤v 3
  · exact hb v hv
  · have h := hb (-v) (by simpa using (le_of_not_ge hv))
    simpa using h

theorem hessianRow_integrable {p : V} (hp : p∈chartDomain) (ht : p 3=0) (j : Fin 4) :
    Integrable (fun x ↦ hessianRow p x j) (law p) := by
  obtain ⟨r,hr,e,hem,hei,he⟩ := integrable_gradient_bound hp ht
  apply hei.abs.mono' (hessianRow_measurable p j).aestronglyMeasurable
  filter_upwards [law_off_join hp] with x hx
  exact (row_opNorm_bound hp ht hr hx (he x) j).trans (max_le (le_abs_self _) (abs_nonneg _))


/-- Feasible-ball version of the relative remainder envelope. Unlike the
interior theorem, this uses no artificial density for negative reciprocal df. -/
theorem relative_envelope {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (j : Fin 4) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, ∃ e : ℝ → ℝ, Measurable e ∧ Integrable e (law p) ∧
      (∫ x,e x ∂law p)<ε ∧
      ∀ᵐ x ∂law p, ∀ q∈chartDomain, ‖q-p‖≤r →
        |gradient x q j-gradient x p j-hessianRow p x j (q-p)|≤e x*‖q-p‖ := by
  obtain ⟨R,hR,E,hEm,hEi,hE⟩ := integrable_gradient_bound hp ht
  let D := (chartDomain∩Metric.closedBall p R) \ {p}
  let L (x : ℝ) (q : V) :=
    |gradient x q j-gradient x p j-hessianRow p x j (q-p)|/‖q-p‖
  have hm (q : V) (hq : q∈D) : Measurable (fun x ↦ L x q) :=
    ((((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) j).measurable.comp (gradient_measurable hq.1.1)).sub
      ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) j).measurable.comp (gradient_measurable hp))).sub
      ((ContinuousLinearMap.measurable_apply (q-p)).comp (hessianRow_measurable p j))).norm.div_const _
  have hc (x : ℝ) : ContinuousOn (L x) D := by
    have h₁ := (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) j).comp_continuousOn
      ((gradient_continuousOn x).mono (show D⊆chartDomain from fun _ h ↦ h.1.1))
    have h₂ : Continuous (fun q : V ↦ hessianRow p x j (q-p)) :=
      (hessianRow p x j).continuous.comp (continuous_id.sub continuous_const)
    exact ((h₁.sub continuousOn_const).sub h₂.continuousOn).abs.div
      ((continuous_id.sub continuous_const).norm.continuousOn)
      (fun q hq ↦ norm_ne_zero_iff.mpr (sub_ne_zero.mpr (fun h ↦ hq.2 h)))
  have hi := hEi.add (hessianRow_integrable hp ht j).norm
  have hb : ∀ᵐ x ∂law p, ∀ q∈D, L x q≤E x+‖hessianRow p x j‖ := by
    apply ae_of_all
    intro x q hq
    have hqne : q≠p := fun he ↦ hq.2 he
    have hpos : 0<‖q-p‖ := norm_pos_iff.mpr (sub_ne_zero.mpr hqne)
    apply (div_le_iff₀ hpos).2
    have h := (PiLp.norm_apply_le (gradient x q-gradient x p) j).trans
      (hE x q hq.1.1 (by simpa [dist_eq_norm] using hq.1.2))
    calc
      _ ≤ |gradient x q j-gradient x p j|+|hessianRow p x j (q-p)| := abs_sub _ _
      _ ≤ E x*‖q-p‖+‖hessianRow p x j‖*‖q-p‖ := add_le_add h ((hessianRow p x j).le_opNorm _)
      _ = _ := by ring
  have hl : ∀ᵐ x ∂law p, ∀ c>0, ∃ W∈𝓝 p, ∀ q∈D∩id ⁻¹' W,L x q≤(0:ℝ)+c := by
    filter_upwards [law_off_join hp] with x hx
    intro c hc
    have hev := Asymptotics.isLittleO_iff.mp (hessianRow_deriv hp ht x hx j).isLittleO hc
    refine ⟨{q | |gradient x q j-gradient x p j-hessianRow p x j (q-p)|≤c*‖q-p‖},hev,?_⟩
    intro q hq
    have hn : 0<‖q-p‖ := norm_pos_iff.mpr (sub_ne_zero.mpr (fun he ↦ hq.1.2 he))
    exact (div_le_iff₀ hn).2 (by simpa using hq.2)
  obtain ⟨U,e,hU,hpU,hem,hei,hub,he⟩ := exists_integrable_neighborhood_envelope
    (z:=p) (domain:=D) (embed:=id) (L:=L) (floor:=fun _ ↦ (0:ℝ))
    (upper:=fun x ↦ E x+‖hessianRow p x j‖) (target:=ε)
    hm hc measurable_const (by simp) hi hb hl (by simpa using hε)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (hU.mem_nhds hpU)
  let s := min (r/2) R
  have hs : 0<s := lt_min (half_pos hr) hR
  refine ⟨s,hs,e,hem,hei,he,?_⟩
  filter_upwards [hub] with x hx q hq hdist
  by_cases hqeq : q=p
  · simp [hqeq]
  have hqD : q∈D := ⟨⟨hq,Metric.mem_closedBall.mpr (by rw [dist_eq_norm]; exact hdist.trans (min_le_right _ _))⟩,hqeq⟩
  have hqU : q∈U := hsub (Metric.mem_ball.mpr (by rw [dist_eq_norm]; exact hdist.trans_lt ((min_le_left _ _).trans_lt (by linarith))))
  have hqL := hx q ⟨hqD,hqU⟩
  exact (div_le_iff₀ (norm_pos_iff.mpr (sub_ne_zero.mpr hqeq))).mp hqL


open ProbabilityTheory
open scoped ENNReal

/-- Relative-score LLN on the feasible neighbourhood, with the Hessian
mean kept explicit. This is the coordinate form of the dimension-free
relative-score argument, using only first moments of the envelopes. -/
theorem relative_score_lln {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : V} (hp : p∈chartDomain) (ht : p 3=0)
    (sample : IIDSample P (law p)) (j : Fin 4) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0, ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ q∈chartDomain, ‖q-p‖≤r →
      |empiricalMean sample (fun x ↦ gradient x q j) n w -
        empiricalMean sample (fun x ↦ gradient x p j) n w -
        (∫ x,hessianRow p x j ∂law p) (q-p)|≤ε*‖q-p‖ := by
  letI := TwoPieceStudentFace.probability hp
  obtain ⟨r,hr,e,hem,hei,he,hbound⟩ := relative_envelope hp ht j (half_pos hε)
  let S (n : ℕ) (w : Ω) := empiricalMean sample (fun x ↦ hessianRow p x j) n w
  let T (n : ℕ) (w : Ω) := empiricalMean sample e n w
  let J := ∫ x,hessianRow p x j ∂law p
  have hE : ∀ᵐ w ∂P, ∀ i : ℕ, ∀ q∈chartDomain, ‖q-p‖≤r →
      |gradient (sample.obs i w) q j-gradient (sample.obs i w) p j-
        hessianRow p (sample.obs i w) j (q-p)|≤e (sample.obs i w)*‖q-p‖ := by
    apply ae_all_iff.mpr
    intro i
    have hh := hbound
    rw [← (sample.law i).map_eq] at hh
    exact ae_of_ae_map (sample.law i).aemeasurable hh
  refine ⟨r,hr,?_⟩
  filter_upwards [sample.empiricalMean_tendsto_ae hem hei,
    sample.empiricalMean_tendsto_ae (hessianRow_measurable p j) (hessianRow_integrable hp ht j),hE] with w hwT hwS hwE
  have hs : Tendsto (fun n ↦ ‖S n w-J‖) atTop (𝓝 0) := by
    have hh := (hwS.sub tendsto_const_nhds (b:=J)).norm
    simpa [J,S] using hh
  filter_upwards [hwT.eventually (Iio_mem_nhds he),hs.eventually (Iio_mem_nhds (half_pos hε))] with n hnT hnS
  intro q hq hd
  let v := q-p
  let R := ∑ i∈Finset.range n, (gradient (sample.obs i w) q j-gradient (sample.obs i w) p j-
    hessianRow p (sample.obs i w) j v)
  have hR : ‖(n:ℝ)⁻¹ • R‖≤T n w*‖v‖ := by
    rw [norm_smul,Real.norm_of_nonneg (by positivity)]
    have hsum : ‖R‖≤∑ i∈Finset.range n,e (sample.obs i w)*‖v‖ :=
      (norm_sum_le _ _).trans (Finset.sum_le_sum fun i _ ↦ hwE i q hq hd)
    calc
      _ ≤ (n:ℝ)⁻¹ * ∑ i∈Finset.range n,e (sample.obs i w)*‖v‖ :=
        mul_le_mul_of_nonneg_left hsum (by positivity)
      _ = _ := by unfold T empiricalMean; rw [← Finset.sum_mul]; simp [smul_eq_mul,mul_assoc]
  have heq : empiricalMean sample (fun x ↦ gradient x q j) n w -
      empiricalMean sample (fun x ↦ gradient x p j) n w - J v =
      (n:ℝ)⁻¹ • R + (S n w-J) v := by
    simp only [R,S,empiricalMean,Finset.sum_sub_distrib,ContinuousLinearMap.sub_apply,
      ContinuousLinearMap.smul_apply,ContinuousLinearMap.sum_apply,smul_sub]
    abel
  change ‖empiricalMean sample (fun x ↦ gradient x q j) n w -
    empiricalMean sample (fun x ↦ gradient x p j) n w - J v‖≤ε*‖v‖
  rw [heq]
  exact (norm_add_le _ _).trans ((add_le_add hR ((S n w-J).le_opNorm v)).trans
    (by
      have h1 := mul_le_mul_of_nonneg_right (show T n w≤ε/2 from hnT.le) (norm_nonneg v)
      have h2 := mul_le_mul_of_nonneg_right hnS.le (norm_nonneg v)
      linarith only [h1,h2]))

end Asymptotics.TwoPieceStudentNormalEnvelope
