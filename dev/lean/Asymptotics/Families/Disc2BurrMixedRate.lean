module

public import Asymptotics.Families.Disc2BurrCollar
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrMixedRate

local notation "sp" => UnivariateML.BurrHeld.softplus

noncomputable def edge {n : ℕ} (d : Fin n → ℝ) (A b w : ℝ) :=
  (n:ℝ)*A*b-(1+A*w)*∑ i,sp ((b-d i)/w)

/-- A competitor beating the sharp Pareto with the same shape
cannot have a negative endpoint. -/
theorem endpoint_nonneg {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    {A b w : ℝ} (hA : 0<A) (hw : 0<w) (h : 0≤edge d A b w) : 0≤b := by
  have H : 0≤(1+A*w)*∑ i,sp ((b-d i)/w) :=
    mul_nonneg (by positivity) (Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _)
  unfold edge at h
  exact nonneg_of_mul_nonneg_right (by linarith : 0≤(n:ℝ)*A*b) (by positivity)

/-- A sufficiently populous fixed rescaled contact window bounds the endpoint
uniformly over the entire bounded width interval. -/
theorem endpoint_upper {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    {A b w M R B : ℝ} (hA : 0<A) (hAB : A≤B) (hw : 0<w) (hM : 0<M)
    (hR : 0<R) (hwM : (n:ℝ)*w≤M)
    (hcount : 3*B*M≤((Finset.univ.filter (fun i ↦ (n:ℝ)*d i≤R)).card:ℝ))
    (h : 0≤edge d A b w) : (n:ℝ)*b≤2*R := by
  classical
  by_contra! hb
  let T := (Finset.univ.filter (fun i : Fin n ↦ (n:ℝ)*d i≤R))
  have hN : (0:ℝ)<n := by exact_mod_cast hn
  have hpos : 0<((n:ℝ)*b-R)/M := by positivity [show 0<(n:ℝ)*b-R by linarith]
  have hsum : (T.card:ℝ)*(((n:ℝ)*b-R)/M)≤∑ i,sp ((b-d i)/w) := by
    calc
      _ = ∑ i∈T, ((n:ℝ)*b-R)/M := by simp
      _ ≤ ∑ i∈T, sp ((b-d i)/w) := by
        apply Finset.sum_le_sum
        intro i hi
        have hi' : (n:ℝ)*d i≤R := (Finset.mem_filter.mp hi).2
        apply le_trans _ (BurrParetoEdge.softplus_ge _)
        have hden : 0<(n:ℝ)*w := by positivity
        rw [show (b-d i)/w=((n:ℝ)*b-(n:ℝ)*d i)/((n:ℝ)*w) by field_simp]
        exact (div_le_div_of_nonneg_left (by linarith) hden hwM).trans
          (div_le_div_of_nonneg_right (by linarith) hden.le)
      _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun i _ _ ↦ BurrParetoEdge.softplus_nonneg _)
  have hh : 3*B*((n:ℝ)*b-R)≤∑ i,sp ((b-d i)/w) := by
    have H := mul_le_mul_of_nonneg_right hcount hpos.le
    calc
      _ = 3*B*M*(((n:ℝ)*b-R)/M) := by field_simp
      _ ≤ _ := H.trans hsum
  have hB : 0<B := hA.trans_le hAB
  have hS : 0≤∑ i,sp ((b-d i)/w) := Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _
  have hE := mul_nonneg (mul_pos hA hw).le hS
  have hBA := mul_le_mul_of_nonneg_right hAB (show 0≤(n:ℝ)*b by linarith)
  have hstrict := mul_pos hB (show 0<(n:ℝ)*b-2*R by linarith)
  unfold edge at h
  nlinarith only [hh,hE,hBA,hstrict,h,mul_pos hB hR]

/-- The exact interior profile for the tail shape, expressed via the
endpoint loss, differs from the sharp exponential rate by a bounded
denominator correction. -/
theorem profile_correction {n : ℕ} (d : Fin n→ℝ) {A b w : ℝ}
    (hA : 0<A) (hw : 0<w) (hb : 0≤b) (h : 0≤edge d A b w) :
    0≤(n:ℝ)*b-w*∑ i,sp ((b-d i)/w) ∧
    (n:ℝ)*b-w*∑ i,sp ((b-d i)/w)≤(n:ℝ)*b := by
  have hS : 0≤∑ i,sp ((b-d i)/w) := Finset.sum_nonneg fun i _ ↦ BurrParetoEdge.softplus_nonneg _
  constructor
  · unfold edge at h
    apply nonneg_of_mul_nonneg_right _ hA
    nlinarith only [h,hS]
  · linarith [mul_nonneg hw.le hS]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem count_eq {a : ℝ} (s : IIDSample P (expMeasure a)) (n : ℕ)
    (r : ℝ) (ω : Ω) :
    Twopiece3UniformCounts.count s n (Iic r) ω =
      ((Finset.univ.filter (fun i : Fin n ↦ s.obs i ω≤r)).card:ℝ) := by
  classical
  unfold Twopiece3UniformCounts.count
  rw [← Fin.sum_univ_eq_sum_range]
  rw [Finset.card_filter]
  push_cast
  apply Finset.sum_congr rfl
  intro i _
  simp [Set.indicator_apply, mem_Iic]

/-- Joint width exclusion on a physical collar, with explicit probability.
The two statistics hold uniformly over all candidate shapes and endpoints. -/
theorem width_collar {a M B ρ b c q δ b₂ c₂ : ℝ}
    (ha : 0<a) (hM : 0<M) (hB : 0<B)
    (hρ : 0<ρ) (hρ1 : ρ≤1) (hρgap : 6<ρ*(6+sp (-6)))
    (hq : 1<q) (hb : 0<b) (hbc : b*q≤c) (hc : c<1-δ)
    (hb₂ : 0<b₂) (hbc₂ : b₂*q≤c₂) (hc₂ : c₂<2/(1+2*δ))
    (hBmark : ρ*B≤b*a) (hBcount : (3/2)*B≤b₂*a)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P {ω | ∃ A x w : ℝ, 0<A ∧ A≤B ∧ 0<w ∧ M/(n:ℝ)≤w ∧ a*w≤δ ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A x w} ≤
    ENNReal.ofReal ((1/(1-δ-c)^2)/(a*M)*(1-q⁻¹)⁻¹) +
    ENNReal.ofReal ((2/(2/(1+2*δ)-c₂)^2)/(a*M)*(1-q⁻¹)⁻¹) := by
  classical
  let E : Set Ω := {ω | ∀ i : ℕ,0≤s.obs i ω}
  have hE : P Eᶜ=0 := by
    apply mem_ae_iff.mp
    apply ae_all_iff.mpr
    intro i
    exact (s.law i).ae_iff (by fun_prop : Measurable (fun d : ℝ ↦ 0≤d)) |>.mpr
      (PowerLayerWidthBounds.exp_support ha)
  let U := {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧
      PowerLayerWidthBounds.layerSum s n w ω<b*(n:ℝ)*a*w}
  let V := {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤δ ∧
      Twopiece3UniformCounts.count s n (Iic (2*w)) ω<b₂*(n:ℝ)*a*w}
  have hsub : {ω | ∃ A x w : ℝ, 0<A ∧ A≤B ∧ 0<w ∧ M/(n:ℝ)≤w ∧ a*w≤δ ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A x w} ⊆ (U ∪ V) ∪ Eᶜ := by
    intro ω hω
    obtain ⟨A,x,w,hA,hAB,hw,hwM,hwδ,hedge⟩ := hω
    by_contra H
    simp only [mem_union,mem_compl_iff,not_or,not_not] at H
    obtain ⟨⟨hU,hV⟩,hgood⟩ := H
    have hN : (0:ℝ)<n := by exact_mod_cast hn
    have hmark : b*(n:ℝ)*a*w≤PowerLayerWidthBounds.layerSum s n w ω :=
      le_of_not_gt fun h ↦ hU ⟨w,hwM,hwδ,h⟩
    have hc' : b₂*(n:ℝ)*a*w≤Twopiece3UniformCounts.count s n (Iic (2*w)) ω :=
      le_of_not_gt fun h ↦ hV ⟨w,hwM,hwδ,h⟩
    rw [count_eq] at hc'
    unfold PowerLayerWidthBounds.layerSum PowerLayerWidthBounds.mark at hmark
    rw [← Fin.sum_univ_eq_sum_range] at hmark
    have hc'' : (3/2)*(n:ℝ)*A*w≤((Finset.univ.filter (fun i : Fin n ↦ s.obs i ω≤2*w)).card:ℝ) := by
      refine le_trans ?_ hc'
      have H := mul_le_mul_of_nonneg_right
        ((mul_le_mul_of_nonneg_left hAB (by norm_num : (0:ℝ)≤3/2)).trans hBcount)
        (show 0≤(n:ℝ)*w by positivity)
      nlinarith only [H]
    have hm'' : ρ*(n:ℝ)*A*w≤∑ i : Fin n,exp (-s.obs i ω/w) := by
      refine le_trans ?_ hmark
      have H := mul_le_mul_of_nonneg_right
        ((mul_le_mul_of_nonneg_left hAB hρ.le).trans hBmark)
        (show 0≤(n:ℝ)*w by positivity)
      nlinarith only [H]
    exact (not_lt_of_ge hedge) (Disc2BurrParetoWidth.width_excluded hn _
      (fun i ↦ hgood i) hA hw hρ hρ1 hρgap hc'' hm'')
  calc
    _ ≤ P ((U∪V)∪Eᶜ) := measure_mono hsub
    _ ≤ P (U∪V)+P Eᶜ := measure_union_le _ _
    _ ≤ P U+P V := by rw [hE,add_zero]; exact measure_union_le _ _
    _ ≤ _ := add_le_add (Disc2BurrCollar.contact_uniform ha hM hq hb hbc hc s hn)
      (Disc2BurrCollar.count_uniform ha hM hq hb₂ hbc₂ hc₂ s hn)

/-- Uniform endpoint exclusion, once the width is localized.
The radius R may be enlarged independently of the sample size. -/
theorem endpoint_collar {a M B R : ℝ} (ha : 0<a) (hB : 0<B)
    (hM : 0<M) (hR : 0<R) (hRM : 3*B*M≤a*R/4)
    (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n)
    (hnR : a*R≤(n:ℝ)) :
    P {ω | ∃ A b w : ℝ,0<A ∧ A≤B ∧ 0<w ∧ (n:ℝ)*w≤M ∧
      0≤edge (fun i : Fin n ↦ s.obs i ω) A b w ∧ 2*R<(n:ℝ)*b} ≤
      ENNReal.ofReal (16/(a*R)) := by
  classical
  have hN : (0:ℝ)<n := by exact_mod_cast hn
  let v := R/(2*(n:ℝ))
  have hv : 0<v := by unfold v; positivity
  have hvδ : a*v≤1/2 := by
    unfold v
    rw [← mul_div_assoc]
    apply (div_le_iff₀ (by positivity)).mpr
    linarith
  have hcut : 2*v=R/(n:ℝ) := by unfold v; ring
  have H := Disc2BurrCollar.count_failure ha hv
    (c:=(1/2:ℝ)) (δ:=(1/2:ℝ)) (by norm_num) hvδ s hn
  have hval : (1/2:ℝ)*(n:ℝ)*a*v=a*R/4 := by unfold v; field_simp; ring
  have hbound : (2/(2/(1+2*(1/2:ℝ))-1/2)^2)/((n:ℝ)*a*v)=16/(a*R) := by
    unfold v
    field_simp
    <;> ring
  rw [hval,hbound] at H
  refine (measure_mono (t:={ω | Twopiece3UniformCounts.count s n (Iic (2*v)) ω<a*R/4}) ?_).trans H
  intro ω hω
  obtain ⟨A,b,w,hA,hAB,hw,hwM,hedge,hend⟩ := hω
  by_contra! hcnt
  change ¬Twopiece3UniformCounts.count s n (Iic (2*v)) ω<a*R/4 at hcnt
  push_neg at hcnt
  rw [count_eq,hcut] at hcnt
  have heq : (Finset.univ.filter (fun i : Fin n ↦ s.obs i ω≤R/(n:ℝ))) =
      (Finset.univ.filter (fun i : Fin n ↦ (n:ℝ)*s.obs i ω≤R)) := by
    ext i
    simp only [Finset.mem_filter,Finset.mem_univ,true_and]
    rw [le_div_iff₀ hN,mul_comm]
  rw [heq] at hcnt
  exact (not_lt_of_ge (endpoint_upper hn _ hA hAB hw hM hR hwM (hRM.trans hcnt) hedge)) hend

/-- Shape profiling is exact, not a uniform LAN approximation. The
denominator correction is bounded by the rescaled endpoint on competitors. -/
theorem profile_rate {n : ℕ} (hn : 0<n) (d : Fin n→ℝ)
    {A b w : ℝ} (hA : 0<A) (hw : 0<w)
    (hmax : IsMaxOn (fun x : ℝ ↦ (n:ℝ)*log x-x*(∑ i,d i)+edge d x b w)
      (Ioi 0) A)
    (hedge : 0≤edge d A b w) :
    A*(∑ i,d i)=n+A*((n:ℝ)*b-w*∑ i,sp ((b-d i)/w)) ∧
    0≤A*(∑ i,d i)-(n:ℝ) ∧
    A*(∑ i,d i)-(n:ℝ)≤A*((n:ℝ)*b) := by
  let S := ∑ i,sp ((b-d i)/w)
  let D := (∑ i,d i)-(n:ℝ)*b+w*S
  have heq (x : ℝ) : (n:ℝ)*log x-x*(∑ i,d i)+edge d x b w =
      (n:ℝ)*log x-x*D-S := by unfold D S edge; ring
  have hmax' : IsMaxOn (fun x : ℝ ↦ (n:ℝ)*log x-x*D-S) (Ioi 0) A := by
    intro x hx
    change (n:ℝ)*log x-x*D-S≤(n:ℝ)*log A-A*D-S
    rw [← heq,← heq]
    exact hmax hx
  have hd : HasDerivAt (fun x : ℝ ↦ (n:ℝ)*log x-x*D-S)
      ((n:ℝ)*A⁻¹-D) A := by
    simpa using (((Real.hasDerivAt_log hA.ne').const_mul (n:ℝ)).sub
      ((hasDerivAt_id A).mul_const D)).sub_const S
  have hlocal : IsLocalMax (fun x : ℝ ↦ (n:ℝ)*log x-x*D-S) A :=
    hmax'.isLocalMax (Ioi_mem_nhds hA)
  have hzero := hlocal.hasDerivAt_eq_zero hd
  have hAD : A*D=n := by
    have H := congrArg (fun x : ℝ ↦ A*x) hzero
    simp only [mul_sub,mul_zero] at H
    rw [show A*((n:ℝ)*A⁻¹)=n by field_simp] at H
    linarith
  have H := profile_correction d hA hw (endpoint_nonneg hn d hA hw hedge) hedge
  have he : A*(∑ i,d i)=n+A*((n:ℝ)*b-w*S) := by
    dsimp [D] at hAD
    nlinarith only [hAD]
  exact ⟨he,by linarith [mul_nonneg hA.le H.1],
    by linarith [mul_le_mul_of_nonneg_left H.2 hA.le]⟩

#print axioms profile_rate
#print axioms endpoint_collar
#print axioms width_collar
#print axioms endpoint_upper
#print axioms profile_correction
end Asymptotics.Disc2BurrMixedRate
end
