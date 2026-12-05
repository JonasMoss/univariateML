module

public import Asymptotics.Families.NSBetaMixedContrast
public import Asymptotics.Families.NSBetaEdge
public import Asymptotics.Families.ParetoClanMixedUniform

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.NSBetaMixedUniform

open NSBetaMixedContrast

/-- The one-moving-endpoint mixed contrast needs only the first inverse
moment. This is valid across both Smith regimes, with the opposite endpoint
held regardless of its edge exponent. -/
theorem mixed_bound {n : ℕ} (d : Fin n→ℝ) (a b A B u : ℝ)
    (hd : ∀ i,0<d i) (hu : ∀ i,|u|≤d i/2) (hU : |u|≤1/2) :
    |contrast d A B u 0 - contrast d a b u 0 -
      (contrast d A B 0 0 - contrast d a b 0 0)|≤
      2 * |u| * (|A-a| * (∑ i,(d i)⁻¹)+(n:ℝ)*(|A-a|+|B-b|)) := by
  rw [shape_interaction]
  simp only [add_zero,sub_self,Finset.sum_const_zero,mul_zero,add_zero]
  have hS : |∑ i, (log (d i+u)-log (d i))|≤2 * |u| * (∑ i,(d i)⁻¹) := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    exact (log_shift_bound (hd i) (hu i)).trans_eq (by ring)
  have hL := log_shift_bound (x:=1) one_pos hU
  rw [log_one,sub_zero,div_one] at hL
  have hsum := abs_add_le (A-a) (B-b)
  have hnonneg : 0≤(n:ℝ) := Nat.cast_nonneg n
  have hB := abs_sub ((A-a)*(∑ i, (log (d i+u)-log (d i)))) ((n:ℝ)*(A-a+B-b)*log (1+u))
  rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg hnonneg] at hB
  refine hB.trans ?_
  have h1 := mul_le_mul_of_nonneg_left hS (abs_nonneg (A-a))
  have h2 := mul_le_mul (show (n:ℝ)*|A-a+B-b|≤(n:ℝ)*(|A-a|+|B-b|) by
      apply mul_le_mul_of_nonneg_left _ hnonneg
      simpa [sub_eq_add_neg,add_assoc] using hsum) hL (abs_nonneg _) (by positivity)
  nlinarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A uniform bound in simultaneous bounded endpoint and root-n shape
windows, on the event that all gaps are comparable. -/
theorem uniform_mixed {a b : ℝ} (ha : 1<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop atTop)
    (hRatio : Tendsto (fun (n : ℕ) ↦ sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (M R ε : ℝ) (hM : 0<M) (hR : 0<R) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ u A B : ℝ, |u|≤M/r n ∧
      |A-a|≤R/sqrt (n:ℝ) ∧ |B-b|≤R/sqrt (n:ℝ) ∧
      (∀ i : Fin n, |u|≤s.obs i w/2) ∧
      ε≤|contrast (fun i : Fin n ↦ s.obs i w) A B u 0 -
        contrast (fun i : Fin n ↦ s.obs i w) a b u 0 -
        (contrast (fun i : Fin n ↦ s.obs i w) A B 0 0 -
         contrast (fun i : Fin n ↦ s.obs i w) a b 0 0)|}) atTop (𝓝 0) := by
  have ha' : 0<a := by linarith
  let := isProbabilityMeasureBeta ha' hb
  have he := NSBetaEdge.edge ha' hb
  have hi := Edge.inverse_moment_integrable he.1 he.2 1 (by simpa using ha)
  simp only [pow_one] at hi
  let f : ℝ→ℝ := fun x ↦ x⁻¹
  let V (n : ℕ) w := 2*M*R*(sqrt (n:ℝ)/r n)*(empiricalMean s f n w+2)
  have hV : TendstoInMeasure P V atTop (fun _ ↦ 0) := by
    have hm : Measurable f := by unfold f; fun_prop
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have h := Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦ hm.comp_aemeasurable (s.law i).aemeasurable)
      exact (((h.const_smul (n:ℝ)⁻¹).add_const 2).const_mul _).aestronglyMeasurable
    · filter_upwards [s.empiricalMean_tendsto_ae hm hi] with w hw
      have H := (hRatio.const_mul (2*M*R)).mul (hw.add_const 2)
      simpa [V,zero_mul] using H
  have hposit : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.1.distance_pos
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendstoInMeasure_iff_norm.mp hV ε hε) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr.eventually (eventually_gt_atTop (2*M)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  apply measure_mono_ae
  filter_upwards [hposit] with w hw
  rintro ⟨u,A,B,hu,hA,hB,hclear,herr⟩
  have hr' : 0<r n := by linarith
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hU : |u|≤1/2 := hu.trans ((div_le_iff₀ hr').mpr (by linarith))
  have H := mixed_bound (fun i : Fin n ↦ s.obs i w) a b A B u (fun i ↦ hw i) hclear hU
  have hsum : 0≤∑ i : Fin n,(s.obs i w)⁻¹ :=
    Finset.sum_nonneg fun i _ ↦ (inv_pos.mpr (hw i)).le
  have h1 : |A-a| * (∑ i : Fin n,(s.obs i w)⁻¹)+(n:ℝ)*(|A-a|+|B-b|)≤
      (R/sqrt (n:ℝ))*((∑ i : Fin n,(s.obs i w)⁻¹)+2*(n:ℝ)) := by
    have H := add_le_add (mul_le_mul_of_nonneg_right hA hsum)
      (mul_le_mul_of_nonneg_left (add_le_add hA hB) (Nat.cast_nonneg n))
    nlinarith
  have h2 := mul_le_mul (show 2 * |u|≤2*(M/r n) by linarith) h1
    (by positivity : 0≤|A-a| * (∑ i : Fin n,(s.obs i w)⁻¹)+(n:ℝ)*(|A-a|+|B-b|))
    (by positivity)
  have hEq : 2*(M/r n)*(R/sqrt (n:ℝ)*((∑ i : Fin n,(s.obs i w)⁻¹)+2*(n:ℝ)))=V n w := by
    unfold V empiricalMean f
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹)]
    simp only [smul_eq_mul]
    have hnR : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn0.ne'
    field_simp [hs.ne',hr'.ne',hnR]
    ring_nf
    rw [sq_sqrt (Nat.cast_nonneg n)]
    ring
  change ε≤‖V n w-0‖
  rw [sub_zero,Real.norm_eq_abs,← hEq]
  exact ((herr.trans H).trans h2).trans (le_abs_self _)


/-- Gap shift when the cleared window is not necessarily half of the
true gap. The ratio B is fixed on a high-probability window. -/
theorem log_shift_ratio {x u B : ℝ} (hx : 0<x) (hB : 1≤B)
    (hg : x/B≤x+u) : |log (x+u)-log x|≤B * |u|/x := by
  have hB0 : 0<B := zero_lt_one.trans_le hB
  have hp : 0<x+u := (div_pos hx hB0).trans_le hg
  have h1 := log_le_sub_one_of_pos (div_pos hp hx)
  have h2 := log_le_sub_one_of_pos (div_pos hx hp)
  rw [log_div hp.ne' hx.ne'] at h1
  rw [log_div hx.ne' hp.ne'] at h2
  rw [show (x+u)/x-1=u/x by field_simp; ring] at h1
  rw [show x/(x+u)-1=(-u)/(x+u) by field_simp; ring] at h2
  have hH : (-u)/(x+u)≤B * |u|/x := by
    apply (div_le_div_iff₀ hp hx).mpr
    have hge := (div_le_iff₀ hB0).mp hg
    have h := mul_le_mul_of_nonneg_right (neg_le_abs u) hx.le
    nlinarith [mul_le_mul_of_nonneg_left hge (abs_nonneg u)]
  have hK : u/x≤B * |u|/x := by
    apply div_le_div_of_nonneg_right _ hx.le
    exact (le_abs_self u).trans (le_mul_of_one_le_left (abs_nonneg _) hB)
  exact abs_le.mpr ⟨by linarith, h1.trans hK⟩

theorem mixed_bound_ratio {n : ℕ} (d : Fin n→ℝ) (a b A B u W : ℝ)
    (hW : 1≤W) (hd : ∀ i,0<d i) (hu : ∀ i,d i/W≤d i+u) (hU : |u|≤1/2) :
    |contrast d A B u 0 - contrast d a b u 0 -
      (contrast d A B 0 0 - contrast d a b 0 0)|≤
      |u| * (W * |A-a| * (∑ i,(d i)⁻¹)+2*(n:ℝ)*(|A-a|+|B-b|)) := by
  rw [shape_interaction]
  simp only [add_zero,sub_self,Finset.sum_const_zero,mul_zero,add_zero]
  have hS : |∑ i, (log (d i+u)-log (d i))|≤W * |u| * (∑ i,(d i)⁻¹) := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro i _
    exact (log_shift_ratio (hd i) hW (hu i)).trans_eq (by ring)
  have hL := log_shift_bound (x:=1) one_pos hU
  rw [log_one,sub_zero,div_one] at hL
  have hsum := abs_add_le (A-a) (B-b)
  have hnonneg : 0≤(n:ℝ) := Nat.cast_nonneg n
  have hB := abs_sub ((A-a)*(∑ i, (log (d i+u)-log (d i)))) ((n:ℝ)*(A-a+B-b)*log (1+u))
  rw [abs_mul,abs_mul,abs_mul,abs_of_nonneg hnonneg] at hB
  refine hB.trans ?_
  have h1 := mul_le_mul_of_nonneg_left hS (abs_nonneg (A-a))
  have h2 := mul_le_mul (show (n:ℝ)*|A-a+B-b|≤(n:ℝ)*(|A-a|+|B-b|) by
      apply mul_le_mul_of_nonneg_left _ hnonneg
      simpa [sub_eq_add_neg,add_assoc] using hsum) hL (abs_nonneg _) (by positivity)
  nlinarith

theorem uniform_mixed_ratio {a b : ℝ} (ha : 1<a) (hb : 0<b)
    (s : IIDSample P (betaMeasure a b)) (r : ℕ→ℝ)
    (hr : Tendsto r atTop atTop)
    (hRatio : Tendsto (fun (n : ℕ) ↦ sqrt (n:ℝ)/r n) atTop (𝓝 0))
    (M R W ε : ℝ) (hW : 1≤W) (hM : 0<M) (hR : 0<R) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ u A B : ℝ, |u|≤M/r n ∧
      |A-a|≤R/sqrt (n:ℝ) ∧ |B-b|≤R/sqrt (n:ℝ) ∧
      (∀ i : Fin n, s.obs i w/W≤s.obs i w+u) ∧
      ε≤|contrast (fun i : Fin n ↦ s.obs i w) A B u 0 -
        contrast (fun i : Fin n ↦ s.obs i w) a b u 0 -
        (contrast (fun i : Fin n ↦ s.obs i w) A B 0 0 -
         contrast (fun i : Fin n ↦ s.obs i w) a b 0 0)|}) atTop (𝓝 0) := by
  have ha' : 0<a := by linarith
  let := isProbabilityMeasureBeta ha' hb
  have he := NSBetaEdge.edge ha' hb
  have hi := Edge.inverse_moment_integrable he.1 he.2 1 (by simpa using ha)
  simp only [pow_one] at hi
  let f : ℝ→ℝ := fun x ↦ x⁻¹
  let V (n : ℕ) w := M*R*(sqrt (n:ℝ)/r n)*(W*empiricalMean s f n w+4)
  have hV : TendstoInMeasure P V atTop (fun _ ↦ 0) := by
    have hm : Measurable f := by unfold f; fun_prop
    apply tendstoInMeasure_of_tendsto_ae
    · intro n
      have h := Finset.aemeasurable_fun_sum (Finset.range n) (fun i _ ↦ hm.comp_aemeasurable (s.law i).aemeasurable)
      exact ((((h.const_smul (n:ℝ)⁻¹).const_mul W).add_const 4).const_mul _).aestronglyMeasurable
    · filter_upwards [s.empiricalMean_tendsto_ae hm hi] with w hw
      have H := (hRatio.const_mul (M*R)).mul ((hw.const_mul W).add_const 4)
      simpa [V,zero_mul] using H
  have hposit : ∀ᵐ w ∂P,∀ i,0<s.obs i w := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0<x) by fun_prop)).mpr he.1.distance_pos
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendstoInMeasure_iff_norm.mp hV ε hε) (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr.eventually (eventually_gt_atTop (2*M)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  apply measure_mono_ae
  filter_upwards [hposit] with w hw
  rintro ⟨u,A,B,hu,hA,hB,hclear,herr⟩
  have hr' : 0<r n := by linarith
  have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn0)
  have hU : |u|≤1/2 := hu.trans ((div_le_iff₀ hr').mpr (by linarith))
  have H := mixed_bound_ratio (fun i : Fin n ↦ s.obs i w) a b A B u W hW (fun i ↦ hw i) hclear hU
  have hsum : 0≤∑ i : Fin n,(s.obs i w)⁻¹ :=
    Finset.sum_nonneg fun i _ ↦ (inv_pos.mpr (hw i)).le
  have h1 : W * |A-a| * (∑ i : Fin n,(s.obs i w)⁻¹)+2*(n:ℝ)*(|A-a|+|B-b|)≤
      (R/sqrt (n:ℝ))*(W*(∑ i : Fin n,(s.obs i w)⁻¹)+4*(n:ℝ)) := by
    have H := add_le_add (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hA (show 0≤W by linarith)) hsum)
      (mul_le_mul_of_nonneg_left (add_le_add hA hB) (show 0≤2*(n:ℝ) by positivity))
    nlinarith
  have h2 := mul_le_mul (hu) h1
    (by positivity [show 0≤W by linarith] : 0≤W * |A-a| * (∑ i : Fin n,(s.obs i w)⁻¹)+2*(n:ℝ)*(|A-a|+|B-b|))
    (by positivity)
  have hEq : (M/r n)*(R/sqrt (n:ℝ)*(W*(∑ i : Fin n,(s.obs i w)⁻¹)+4*(n:ℝ)))=V n w := by
    unfold V empiricalMean f
    rw [Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ (s.obs i w)⁻¹)]
    simp only [smul_eq_mul]
    have hnR : (n:ℝ)≠0 := Nat.cast_ne_zero.mpr hn0.ne'
    field_simp [hs.ne',hr'.ne',hnR]
    ring_nf
    rw [sq_sqrt (Nat.cast_nonneg n)]
    ring
  change ε≤‖V n w-0‖
  rw [sub_zero,Real.norm_eq_abs,← hEq]
  exact ((herr.trans H).trans h2).trans (le_abs_self _)


end Asymptotics.NSBetaMixedUniform
