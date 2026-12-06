module

public import Asymptotics.Families.Twopiece4GedPathLaw
public import Asymptotics.Families.ExpWeibullLayer

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftLayerRace
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw

/-- The edge count is transformed pointwise before summation. The
empty padded marks are zero, not additional observations at contact. -/
noncomputable def transformedTail (K : ℝ→ℝ) (n : ℕ) (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  ∑ i∈Finset.range (n-1),K (exp p.2*raceTerm n x i p.1)

noncomputable def transformedLimit (K : ℝ→ℝ) (x : ℕ→ℝ) (p : ℝ×ℝ) :=
  ∑' i,K (exp p.2*heat (gap x i) p.1)

theorem transformed_uniform {K : ℝ→ℝ} (hK : Continuous K)
    {C : ℝ} (hC : 0≤C) (hb : ∀ u≥0,‖K u‖≤C*u)
    {x : ℕ→ℝ} (hx : ∀ j,0<x j) {R S : ℝ} (hR : 0<R)
    (hs : Summable (fun i ↦ exp (-gap x i/R))) :
    TendstoUniformlyOn (fun n p ↦ transformedTail K n x p) (transformedLimit K x)
      atTop (Icc 0 R ×ˢ Icc 0 S) := by
  let D := Icc (0:ℝ) R ×ˢ Icc (0:ℝ) S
  have h0 : K 0=0 := by
    have H := hb 0 le_rfl
    simpa using H
  let A (i : ℕ) := C*exp S*exp (-gap x i/R)
  have hA : Summable A := hs.mul_left _
  have hbound (n i : ℕ) (p : ℝ×ℝ) (hp : p∈D) :
      ‖K (exp p.2*raceTerm n x i p.1)‖≤A i := by
    obtain ⟨h0,h1,h2⟩ := raceTerm_bound hx hR n i hp.1
    apply (hb _ (mul_nonneg (exp_pos _).le h0)).trans
    unfold A
    have H := mul_le_mul (exp_le_exp.mpr hp.2.2) (h1.trans h2) h0 (exp_pos _).le
    nlinarith only [mul_le_mul_of_nonneg_left H hC]
  have hbound' (i : ℕ) (p : ℝ×ℝ) (hp : p∈D) :
      ‖K (exp p.2*heat (gap x i) p.1)‖≤A i := by
    have h0 := heat_nonneg (gap x i) p.1
    apply (hb _ (mul_nonneg (exp_pos _).le h0)).trans
    unfold A
    have H := mul_le_mul (exp_le_exp.mpr hp.2.2) (raceTerm_bound hx hR 0 i hp.1).2.2 h0 (exp_pos _).le
    nlinarith only [mul_le_mul_of_nonneg_left H hC]
  have hterm (i : ℕ) : TendstoUniformlyOn (fun n (p : ℝ×ℝ) ↦ K (exp p.2*raceTerm n x i p.1))
      (fun p ↦ K (exp p.2*heat (gap x i) p.1)) atTop D := by
    have hu := (isCompact_Icc : IsCompact (Icc (0:ℝ) (exp S))).uniformContinuousOn_of_continuous hK.continuousOn
    rw [Metric.uniformContinuousOn_iff] at hu
    rw [Metric.tendstoUniformlyOn_iff]
    intro ε hε
    obtain ⟨δ,hδ,hδB⟩ := hu ε hε
    have h := (Metric.tendstoUniformlyOn_iff.mp (raceTerm_uniform hx i R))
      (δ/exp S) (div_pos hδ (exp_pos _))
    filter_upwards [h] with n hn p hp
    obtain ⟨h0,h1,h2⟩ := raceTerm_bound hx hR n i hp.1
    have hh := heat_nonneg (gap x i) p.1
    have hg : exp (-gap x i/R)≤1 := exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg
      (neg_nonpos.mpr (gap_pos hx i).le) hR.le)
    have hc : exp p.2≤exp S := exp_le_exp.mpr hp.2.2
    apply hδB
    · exact ⟨mul_nonneg (exp_pos _).le hh,by simpa using mul_le_mul hc (h2.trans hg) hh (exp_pos S).le⟩
    · exact ⟨mul_nonneg (exp_pos _).le h0,by simpa using mul_le_mul hc ((h1.trans h2).trans hg) h0 (exp_pos S).le⟩
    rw [Real.dist_eq,← mul_sub,abs_mul,abs_of_pos (exp_pos _)]
    have H := hn p.1 hp.1
    rw [Real.dist_eq] at H
    calc
      _ ≤ exp S*|heat (gap x i) p.1-raceTerm n x i p.1| := mul_le_mul_of_nonneg_right hc (abs_nonneg _)
      _ < δ := by
        have H' := mul_lt_mul_of_pos_left H (exp_pos S)
        rwa [mul_div_cancel₀ _ (exp_pos S).ne'] at H'
  have htrunc := tendstoUniformlyOn_tsum_nat (f:=fun i p ↦ K (exp p.2*heat (gap x i) p.1)) hA
    (s:=D) hbound'
  rw [Metric.tendstoUniformlyOn_iff] at htrunc ⊢
  intro ε hε
  obtain ⟨M,hM⟩ := (htrunc (ε/3) (by positivity)).exists
  have htail : ∃ N : ℕ, ∀ n≥N, ∑ i∈Finset.range n \ Finset.range N,A i≤ε/3 := by
    have H := hA.hasSum.tendsto_sum_nat
    obtain ⟨N,hN⟩ := eventually_atTop.mp (Metric.tendsto_nhds.mp H (ε/6) (by positivity))
    refine ⟨N,fun n hn ↦ ?_⟩
    have Hn := hN n hn
    have HN := hN N le_rfl
    rw [Real.dist_eq] at Hn HN
    have HH := Finset.sum_sdiff (f:=A) (Finset.range_subset_range.mpr hn)
    linarith [(abs_lt.mp Hn).2,(abs_lt.mp HN).1,HH]
  obtain ⟨N,hN⟩ := htail
  obtain ⟨M',hM'⟩ := eventually_atTop.mp (htrunc (ε/3) (by positivity))
  let J := max M' N
  have hfinite : ∀ᶠ n : ℕ in atTop,∀ i∈Finset.range J,∀ p∈D,
      dist (K (exp p.2*raceTerm n x i p.1)) (K (exp p.2*heat (gap x i) p.1))<ε/(3*(J+1)) := by
    rw [Filter.eventually_all_finset]
    intro i hi
    exact ((Metric.tendstoUniformlyOn_iff.mp (hterm i)) (ε/(3*(J+1))) (by positivity)).mono fun n hn p hp ↦ by rw [dist_comm]; exact hn p hp
  filter_upwards [hfinite,eventually_gt_atTop J] with n hn hnJ p hp
  let f (i : ℕ) := K (exp p.2*raceTerm n x i p.1)
  let g (i : ℕ) := K (exp p.2*heat (gap x i) p.1)
  have hJ : J≤n-1 := by omega
  have hpart : |(∑ i∈Finset.range J,f i)-(∑ i∈Finset.range J,g i)|≤ε/3 := by
    rw [← Finset.sum_sub_distrib]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    calc
      _ ≤ ∑ i∈Finset.range J,ε/(3*(J+1)) := Finset.sum_le_sum fun i hi ↦ by
        have H := hn i hi p hp
        rw [Real.dist_eq] at H
        exact H.le
      _ ≤ _ := by
        simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        have hd : 0<3*((J:ℝ)+1) := by positivity
        rw [← mul_div_assoc]
        apply (div_le_iff₀ hd).mpr
        nlinarith
  have htail' : |(∑ i∈Finset.range (n-1),f i)-(∑ i∈Finset.range J,f i)|≤ε/3 := by
    rw [← Finset.sum_sdiff (Finset.range_subset_range.mpr hJ),add_sub_cancel_right]
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    have H := Finset.sum_le_sum (s:=Finset.range (n-1) \ Finset.range J) (fun i _ ↦ by
      simpa only [f,Real.norm_eq_abs] using hbound n i p hp)
    apply H.trans
    apply le_trans _ (hN (n-1) (le_trans (le_max_right _ _) hJ))
    apply Finset.sum_le_sum_of_subset_of_nonneg
    · intro i hi
      simp only [Finset.mem_sdiff,Finset.mem_range] at hi ⊢
      exact ⟨hi.1,fun h ↦ hi.2 (h.trans_le (le_max_right _ _))⟩
    · intro i _ _
      unfold A
      positivity
  have hlim := hM' J (le_max_left _ _) p hp
  rw [Real.dist_eq] at hlim ⊢
  unfold transformedLimit transformedTail
  rw [abs_sub_comm]
  change |(∑ i∈Finset.range (n-1),f i)-∑' i,g i|<ε
  have H := abs_sub_le (∑ i∈Finset.range (n-1),f i) (∑ i∈Finset.range J,f i) (∑' i,g i)
  have H' := abs_sub_le (∑ i∈Finset.range J,f i) (∑ i∈Finset.range J,g i) (∑' i,g i)
  rw [abs_sub_comm] at hlim
  linarith only [H,H',hpart,htail',hlim]

#print axioms transformed_uniform
end Asymptotics.LeftLayerRace
