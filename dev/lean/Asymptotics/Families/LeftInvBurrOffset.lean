module
public import Asymptotics.Families.LeftInvBurrWidth

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftInvBurrOffset
open LeftInvBurrWidth LeftInvBurrLocal LeftInvBurrRate Twopiece4GedProfilePath
open Burr (Chart domain)
local notation "sp" => UnivariateML.BurrHeld.softplus
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem offset_bound {n : ℕ} (hn : 0<n) (y : Fin n→ℝ) (hy : ∀ i,0≤y i)
    {q : Chart} (hq : competitive hn y q) {L C Amax : ℝ} (hL : 0<L) (hC : 0<C) (hAmax : 0<Amax)
    (hW : (n:ℝ)*q.2.1⁻¹≤L) (hA : q.1*q.2.1≤Amax)
    (hcount : 2*Amax*L≤((Finset.univ.filter (fun i ↦ y i≤2*C/n)).card:ℝ)) :
    let z := q.2.1*(q.2.2-first hn y)
    0<z ∧ z≤4*Amax*C ∧ (n:ℝ)*|q.2.2-first hn y|≤4*Amax*C*L := by
  dsimp only
  let M := first hn y
  let z := q.2.1*(q.2.2-M)
  let A := q.1*q.2.1
  have hb := hq.1.2.1
  have hk := hq.1.1
  obtain ⟨hz,hthin⟩ := contact_offset hn y hq
  have hM : 0≤M := by obtain ⟨j,hj⟩ := first_witness hn y; unfold M; rw [hj]; exact hy j
  have hbnd : q.2.1≤Amax*n := by
    have H := mul_le_mul_of_nonneg_right hA (Nat.cast_nonneg (α:=ℝ) n)
    have H' := mul_lt_mul_of_pos_right hthin hb
    nlinarith only [H,H']
  have hnk : (n:ℝ)*q.1≤Amax*L := by
    have H := mul_le_mul hA hW (mul_nonneg (Nat.cast_nonneg n) (inv_nonneg.mpr hb.le)) hAmax.le
    have he : q.1*q.2.1*((n:ℝ)*q.2.1⁻¹)=(n:ℝ)*q.1 := by field_simp [hb.ne']
    rwa [he] at H
  have H := exact_increment hn y hq.1
  dsimp only at H
  have heq (i : Fin n) : ((q.2.2-first hn y)-(y i-first hn y))/q.2.1⁻¹=q.2.1*(q.2.2-y i) := by rw [div_inv_eq_mul]; ring
  rw [show q.1*q.2.1*q.2.1⁻¹=q.1 by rw [mul_assoc,mul_inv_cancel₀ hb.ne',mul_one]] at H
  simp_rw [heq] at H
  have hwin := hq.2 A (mul_pos hk hb)
  have hS : (1+q.1)*(∑ i,sp (q.2.1*(q.2.2-y i)))≤(n:ℝ)*q.1*z := by
    have hh : (n:ℝ)*(q.1*q.2.1)*(q.2.2-first hn y)=(n:ℝ)*q.1*z := by unfold z M; ring
    rw [hh] at H
    linarith only [H,hwin]
  have hZ : z≤4*Amax*C := by
    by_contra! hh
    let I := Finset.univ.filter (fun i : Fin n ↦ y i≤2*C/n)
    have hpoint (i : Fin n) (hi : i∈I) : z/2≤sp (q.2.1*(q.2.2-y i)) := by
      have hi' := (Finset.mem_filter.mp hi).2
      have h1 : q.2.1*y i≤2*Amax*C := by
        have H := mul_le_mul hbnd hi' (hy i) (by positivity : 0≤Amax*n)
        have he : Amax*n*(2*C/n)=2*Amax*C := by field_simp [Nat.cast_ne_zero.mpr hn.ne']
        rwa [he] at H
      have h2 := mul_nonneg hb.le hM
      have h3 := BurrParetoEdge.softplus_ge (q.2.1*(q.2.2-y i))
      unfold z M at *
      nlinarith only [hh,h1,h2,h3]
    have hsum : (I.card:ℝ)*(z/2)≤∑ i,sp (q.2.1*(q.2.2-y i)) := by
      calc
        _ = ∑ _∈I,z/2 := by simp [nsmul_eq_mul]
        _ ≤ ∑ i∈I,sp (q.2.1*(q.2.2-y i)) := Finset.sum_le_sum hpoint
        _ ≤ _ := Finset.sum_le_sum_of_subset_of_nonneg (Finset.subset_univ _) (fun i _ _ ↦ BurrParetoEdge.softplus_nonneg _)
    have hP := mul_le_mul_of_nonneg_right hcount (half_pos hz).le
    have hPos := mul_pos (mul_pos hAmax hL) hz
    have h1 : Amax*L*z≤∑ i,sp (q.2.1*(q.2.2-y i)) := by
      change 2*Amax*L≤(I.card:ℝ) at hcount
      nlinarith only [hP,hsum]
    have h2 := mul_le_mul_of_nonneg_left h1 hk.le
    have h3 := mul_le_mul_of_nonneg_right hnk hz.le
    have h4 := mul_pos hk hPos
    nlinarith only [hS,h1,h2,h3,h4]
  have hpos : 0<q.2.2-M := (mul_pos_iff_of_pos_left hb).mp hz
  refine ⟨hz,hZ,?_⟩
  rw [abs_of_pos hpos]
  have he : (n:ℝ)*q.2.1⁻¹*z=(n:ℝ)*(q.2.2-M) := by unfold z; field_simp [hb.ne']
  have H := mul_le_mul hW hZ hz.le hL.le
  rw [he] at H
  nlinarith only [H]

/-- With probability tending to one outside an arbitrarily small tail,
all competitors have both scaled width and contact offset bounded. -/
theorem uniform_coords (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    ∀ η : ℝ≥0∞,0<η → ∃ L>0,∃ S>0, ∀ᶠ n in atTop,
      P {w | ∃ q : Chart,∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q ∧
        ((n:ℝ)*q.2.1⁻¹>L ∨ q.2.1*(q.2.2-first hn (fun i : Fin n ↦ s.obs i w))>S)}<η := by
  intro η hη
  let _ := isProbabilityMeasure_expMeasure ha
  have hη3 : 0<η/3 := ENNReal.div_pos (hη.ne') (by norm_num)
  obtain ⟨L,hL,hwidth⟩ := uniform_width ha s (η/3) hη3
  obtain ⟨C,hC,hCL,hCt⟩ := ((eventually_gt_atTop (0:ℝ)).and
    ((eventually_ge_atTop (4*L)).and ((tail_tends (8/a)).eventually (Iio_mem_nhds hη3)))).exists
  obtain ⟨G,hG,hcol⟩ := free_competitors_near ha s a 1 ha one_pos
  obtain ⟨J,hJ,hmean⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let W (n : ℕ) := G n∩J n
  have hW := GenGammaFreePowerConfine.failure_inter hG hJ
  refine ⟨L,hL,8*a*C,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hwidth,hW.eventually (Iio_mem_nhds hη3),
    eventually_ge_atTop (Nat.ceil (8*a*C))] with n hn hnW hnF hnlarge
  let B := {w | Twopiece3UniformCounts.count s n (Iic (2*(C/n))) w<a*C}
  have hB : P B<η/3 := by
    have hnR : 0<(n:ℝ) := Nat.cast_pos.mpr hn
    have hlarge : 8*a*C≤n := (Nat.le_ceil _).trans (Nat.cast_le.mpr hnlarge)
    have hwδ : a*(C/n)≤1/8 := by
      rw [← mul_div_assoc]
      exact (div_le_iff₀ hnR).mpr (by linarith)
    have H := Disc2BurrCollar.count_failure ha (div_pos hC hnR) (c:=1)
      (by norm_num : (1:ℝ)<2/(1+2*(1/8))) hwδ s hn
    have he : (n:ℝ)*a*(C/n)=a*C := by field_simp [hnR.ne']
    rw [he] at H
    norm_num at H
    rw [he] at H
    have h' : P B≤ENNReal.ofReal (8/a/C) := by
      refine H.trans ?_
      apply ENNReal.ofReal_le_ofReal
      field_simp [ha.ne',hC.ne']
      norm_num
    exact h'.trans_lt hCt
  let A := {w | ∃ q : Chart,(∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q) ∧ L<(n:ℝ)*q.2.1⁻¹}
  have hsub : {w | ∃ q : Chart,∃ hn : 0<n,competitive hn (fun i : Fin n ↦ s.obs i w) q ∧
      ((n:ℝ)*q.2.1⁻¹>L ∨ q.2.1*(q.2.2-first hn (fun i : Fin n ↦ s.obs i w))>8*a*C)}⊆A∪(W n)ᶜ∪B := by
    intro w hw
    obtain ⟨q,hn',hq,hbad⟩ := hw
    by_contra! h
    have hW' : w∈W n := by by_contra hh; exact h (Or.inl (Or.inr hh))
    have hy (i : Fin n) : 0≤s.obs i w := ((hmean n w hW'.2).1 i).le
    have hA := (hcol n w hn hW'.1 q hq.1 (competitive_truth hn ha _ hy hq)).2.2
    have hA' : q.1*q.2.1≤2*a := by linarith [(abs_lt.mp hA).2]
    have hwid : (n:ℝ)*q.2.1⁻¹≤L := le_of_not_gt fun hh ↦ h (Or.inl (Or.inl ⟨q,⟨hn,hq⟩,hh⟩))
    have hcount : a*C≤Twopiece3UniformCounts.count s n (Iic (2*(C/n))) w := le_of_not_gt fun hh ↦ h (Or.inr hh)
    rw [count_eq ha] at hcount
    have H := mul_le_mul_of_nonneg_left hCL ha.le
    have hcount' : 2*(2*a)*L≤((Finset.univ.filter (fun i : Fin n ↦ s.obs i w≤2*C/n)).card:ℝ) := by
      rw [show 2*C/n=2*(C/n) by ring]
      linarith
    obtain ⟨_,hz,_⟩ := offset_bound hn _ hy hq hL hC (by positivity : 0<2*a) hwid hA' hcount'
    exact hbad.elim (not_lt_of_ge hwid) (fun hh ↦ by linarith)
  calc
    _ ≤ P (A∪(W n)ᶜ∪B) := measure_mono hsub
    _ ≤ P A+P (W n)ᶜ+P B := (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
    _ < η/3+η/3+η/3 := ENNReal.add_lt_add (ENNReal.add_lt_add hnW hnF) hB
    _ = η := by
      rw [← ENNReal.add_div,← ENNReal.add_div, ← two_mul, ← add_one_mul]
      norm_num
      rw [mul_comm (3:ℝ≥0∞) η,ENNReal.mul_div_cancel_right (by norm_num : (3:ℝ≥0∞)≠0) (by norm_num : (3:ℝ≥0∞)≠∞)]

#print axioms uniform_coords
end Asymptotics.LeftInvBurrOffset
