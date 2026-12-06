module

public import Asymptotics.Families.NSBetaConditionalJoint
public import Asymptotics.Families.NSBetaConditionalTwoBelowTwoFit
public import Asymptotics.Families.NSBetaTwoEdgeInteraction

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaConditionalOpposite

open NSBetaMixedContrast NSBetaConditionalStatistics
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "nuisance" => NSBetaCriticalJoint.nuisance

/-- Exact endpoint perturbation of the deleted sample objective, when the
left endpoint is plugged in at the observed minimum m and the right endpoint
moves by v. The observation at m must be removed also from the right-gap sum. -/
noncomputable def correction (n : ℕ) (A B m v : ℝ) :=
  -(B-1)*(log (1-m+v)-log (1-m))+
    (A+B-1)*(log (1+v)-((n:ℝ)-1)*(log (1-m+v)-log (1-m)-log (1+v)))

theorem correction_bound {n : ℕ} (hn : 0<n) {A B m v C : ℝ}
    (hm : 0≤m) (hm1 : m≤1/4) (hv : |v|≤1/4)
    (hB : |B-1|≤C) (hAB : |A+B-1|≤C) :
    |correction n A B m v|≤C*(6*|v|+4*(n:ℝ)*m*|v|) := by
  have hC : 0≤C := (abs_nonneg _).trans hB
  have hshift := log_shift_bound (x:=1-m) (t:=v) (by linarith)
    (by linarith : |v|≤(1-m)/2)
  have hshift' : |log (1-m+v)-log (1-m)|≤4*|v| := by
    apply hshift.trans
    apply (div_le_iff₀ (show 0<1-m by linarith)).mpr
    nlinarith [mul_nonneg (abs_nonneg v) (show 0≤1/2-m by linarith)]
  have hu := log_shift_bound (x:=1) (t:=v) one_pos (by linarith : |v|≤1/2)
  rw [log_one,sub_zero,div_one] at hu
  have hi := width_interaction_bound (u := -m) (v := v)
    (by rw [abs_neg,abs_of_nonneg hm]; exact hm1) hv
  have hi' : |log (1-m+v)-log (1-m)-log (1+v)|≤4*m*|v| := by
    simpa only [← sub_eq_add_neg,abs_neg,abs_of_nonneg hm] using hi
  have hn' : (1:ℝ)≤n := by exact_mod_cast hn
  have hN : 0≤(n:ℝ)-1 := by linarith
  unfold correction
  apply (abs_add_le _ _).trans
  rw [abs_mul,abs_neg,abs_mul]
  have hfirst := mul_le_mul hB hshift' (abs_nonneg _) hC
  have hsecond : |log (1+v)-((n:ℝ)-1)*(log (1-m+v)-log (1-m)-log (1+v))|
      ≤2*|v|+4*(n:ℝ)*m*|v| := by
    apply (abs_sub _ _).trans
    rw [abs_mul,abs_of_nonneg hN]
    have H := mul_le_mul_of_nonneg_left hi' hN
    nlinarith [mul_nonneg hm (abs_nonneg v)]
  have HH := mul_le_mul hAB hsecond (abs_nonneg _) hC
  nlinarith

/-- Contrast conditional on the observed minimum, centered at the true
shapes and the true opposite endpoint. -/
noncomputable def conditionalContrast (p : V) (e : Fin k ↪ Fin 2)
    (s : IIDSample P (betaMeasure (p 0) (p 1))) (n : ℕ) (w : Ω) (z : ℝ×F) :=
  let q := nuisance p e n z.2
  let m := Threshold.sampleMin s n w
  NSBetaConditionalJoint.jointContrast p e s n w z.2+
    (contrast (fun i : Fin n ↦ s.obs i w) (q 0) (q 1) 0 z.1-
      contrast (fun i : Fin n ↦ s.obs i w) (q 0) (q 1) 0 0)+
    correction n (q 0) (q 1) m z.1

/-- Any bounded root-n opposite-endpoint window (including smaller critical
windows) has negligible correction from deletion and moving the left endpoint.
This comparison is independent of whether the opposite endpoint is regular. -/
theorem uniform_correction {p : V} (ha : 0<p 0) (hb : 0<p 1) (ha1 : p 0≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (betaMeasure (p 0) (p 1)))
    (M ε : ℝ) (hM : 0<M) (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {w | ∃ z : ℝ×F, |z.1|≤M/sqrt (n:ℝ) ∧ ‖z.2‖≤M ∧
        ε≤|correction n (nuisance p e n z.2 0) (nuisance p e n z.2 1)
          (Threshold.sampleMin s n w) z.1|}) atTop (𝓝 0) := by
  let C := p 0+p 1+4
  have hC : 0<C := by dsimp [C]; linarith
  let δ := ε/(8*C*M)
  have hδ : 0<δ := by dsimp [δ]; positivity
  let := isProbabilityMeasureBeta ha hb
  have H := tendstoInMeasure_iff_norm.mp
    (SupportExtremePlugIn.minimum_rootN_negligible (NSBetaEdge.edge ha hb).1 (by linarith) s) δ hδ
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ), hs.eventually (eventually_gt_atTop
    (max (max (4*M) (4*δ)) (max (12*C*M/ε) M)))] with n hn hlarge
  have hs0 : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have h1 : M/sqrt (n:ℝ)<1/4 := by
    apply (div_lt_iff₀ hs0).mpr
    linarith [(le_max_left (4*M) (4*δ)).trans
      (le_max_left (max (4*M) (4*δ)) (max (12*C*M/ε) M))]
  have h2 : δ/sqrt (n:ℝ)<1/4 := by
    apply (div_lt_iff₀ hs0).mpr
    linarith [(le_max_right (4*M) (4*δ)).trans
      (le_max_left (max (4*M) (4*δ)) (max (12*C*M/ε) M))]
  have h3 : 6*C*(M/sqrt (n:ℝ))<ε/2 := by
    have hh := (div_lt_iff₀ hε).mp ((le_max_left (12*C*M/ε) M).trans_lt
      ((le_max_right (max (4*M) (4*δ)) (max (12*C*M/ε) M)).trans_lt hlarge))
    rw [← mul_div_assoc]
    exact (div_lt_iff₀ hs0).mpr (by nlinarith)
  apply measure_mono_ae
  filter_upwards [NSBetaConditionalFit.beta_sample_good s hn] with w hw
  rintro ⟨z,hz,hv,herr⟩
  by_contra! hbad
  let m := Threshold.sampleMin s n w
  obtain ⟨j,hj,hpos,hstrict⟩ := hw
  have hm : 0≤m := by
    dsimp [m]
    rw [← hj]
    exact (hpos j).1.le
  have hsmall : sqrt (n:ℝ)*m<δ := by
    change ‖sqrt (n:ℝ)*m-0‖<δ at hbad
    rw [sub_zero,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg hs0.le hm)] at hbad
    exact hbad
  have hm1 : m≤1/4 := ((lt_div_iff₀ hs0).mpr (by rwa [mul_comm])).le.trans h2.le
  let q := nuisance p e n z.2
  have hq (i : Fin 2) : |q i-p i|≤1/4 :=
    ((NSBetaCriticalJoint.nuisance_norm e hn z.2 i).trans
      (div_le_div_of_nonneg_right hv hs0.le)).trans h1.le
  have hbq : |q 1-1|≤C := by
    have H := abs_le.mp (hq 1)
    apply abs_le.mpr
    constructor <;> dsimp [C] <;> linarith
  have habq : |q 0+q 1-1|≤C := by
    have H := abs_le.mp (hq 0)
    have J := abs_le.mp (hq 1)
    apply abs_le.mpr
    constructor <;> dsimp [C] <;> linarith
  have HH := correction_bound hn hm hm1 (hz.trans h1.le) hbq habq
  have hprod : (n:ℝ)*m*|z.1|≤M*(sqrt (n:ℝ)*m) := by
    calc
      _ ≤ (n:ℝ)*m*(M/sqrt (n:ℝ)) :=
        mul_le_mul_of_nonneg_left hz (by positivity)
      _ = _ := by
        field_simp [hs0.ne']
        nlinarith [sq_sqrt (Nat.cast_nonneg n)]
  have hδeq : 4*C*M*δ=ε/2 := by
    dsimp [δ]
    field_simp [hC.ne',hM.ne']
    <;> ring
  have H1 := mul_le_mul_of_nonneg_left hz (show 0≤6*C by positivity)
  have H2 := mul_le_mul_of_nonneg_left hprod (show 0≤4*C by positivity)
  have H3 := mul_lt_mul_of_pos_left hsmall (show 0<4*C*M by positivity)
  nlinarith

end Asymptotics.NSBetaConditionalOpposite
