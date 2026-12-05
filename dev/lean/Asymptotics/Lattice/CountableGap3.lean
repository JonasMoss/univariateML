module

public import Asymptotics.Lattice.UniformCells
import all Asymptotics.Lattice.UniformCells
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.Lattice

private theorem tail_integral_zero (μ : Measure ℕ) {f : ℕ→ℝ} (hf : Integrable f μ) :
    Tendsto (fun m : ℕ ↦ ∫ k in Ici m, f k ∂μ) atTop (𝓝 0) := by
  have h : Antitone (fun m : ℕ ↦ Ici m) := fun _ _ h ↦ Ici_subset_Ici.mpr h
  have ht := h.tendsto_setIntegral (fun _ ↦ MeasurableSet.of_discrete) hf.integrableOn
  have he : (⋂ m : ℕ, Ici m)=∅ := by
    ext k
    simp
    exact ⟨k+1,by omega⟩
  rw [he,setIntegral_empty] at ht
  exact ht

private theorem cellFreq_truncated_sum {n : ℕ} (x : Fin n→ℕ)
    (F : Finset ℕ) (g : ℕ→ℝ) :
    ∑ k∈F, cellFreq x k*g k = (∑ i, (F:Set ℕ).indicator g (x i))/n := by
  classical
  have he (a : ℕ) : cellFreq x a*g a =
      (∑ i, ({a}:Set ℕ).indicator (fun _ ↦ (1:ℝ)) (x i)*g a)/n := by
    unfold cellFreq
    rw [← Finset.sum_mul]
    ring
  simp_rw [he]
  rw [← Finset.sum_div,Finset.sum_comm]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  by_cases h : x i∈F
  · rw [Finset.sum_eq_single_of_mem (x i) h]
    · simp [h]
    · intro b _ hb
      simp [Set.indicator_of_notMem,Ne.symm hb]
  · rw [Set.indicator_of_notMem (by exact h)]
    apply Finset.sum_eq_zero
    intro b hb
    have hh : x i≠b := fun e ↦ h (e ▸ hb)
    simp [Set.indicator_of_notMem,hh]

/-- Uniform likelihood exclusion on a countable support for competitors
which lose a fixed amount of total mass off that support. The truth's
log mass needs to be integrable, but no global candidate log envelope
or compact parameter space is assumed. -/
theorem countable_missingMass_gap {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (μ : Measure ℕ) [IsProbabilityMeasure μ] (s : IIDSample P μ)
    (hp : ∀ k, 0<μ.real {k})
    (hi : Integrable (fun k ↦ -log (μ.real {k})) μ)
    (δ : ℝ) (hδ : 0<δ) (hδ1 : δ≤1)
    (C : Set (ℕ→ℝ)) (hq : ∀ q∈C, ∀ k, q k∈Icc 0 1)
    (hs : ∀ q∈C, ∀ m : ℕ, ∑ k∈Finset.range m, q k≤1-δ) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q∈C,
      (∏ i : Fin n, q (s.obs i ω)) < ∏ i : Fin n, μ.real {s.obs i ω} := by
  let p (k : ℕ) := μ.real {k}
  let ε := δ/8
  have hε : 0<ε := by dsimp [ε]; positivity
  have htail := tail_integral_zero μ hi
  have hprob := tail_integral_zero μ (integrable_const (1:ℝ))
  obtain ⟨m,hm1,hm2⟩ := ((htail.eventually (Iio_mem_nhds hε)).and
    (hprob.eventually (Iio_mem_nhds hε))).exists
  let F := Finset.range m
  let g : ℕ→ℝ := (Ici m).indicator (fun k ↦ -log (p k))
  have hg : Integrable g μ := hi.indicator MeasurableSet.of_discrete
  have hgm : (∫ k, g k ∂μ)<ε := by
    unfold g
    rw [integral_indicator MeasurableSet.of_discrete]
    exact hm1
  have hF : ∑ k∈F,p k>1-ε := by
    have hh : μ.real (Ici m)<ε := by simpa [integral_const] using hm2
    have he : (↑F : Set ℕ)ᶜ=Ici m := by ext k; simp [F]
    rw [← he,probReal_compl_eq_one_sub F.measurableSet,← sum_measureReal_singleton] at hh
    dsimp [p]
    linarith
  have hfreq : ∀ᵐ ω ∂P, ∀ k∈F,
      Tendsto (fun n ↦ cellFreq (fun i : Fin n ↦ s.obs i ω) k) atTop (𝓝 (p k)) := by
    have h := ae_all_iff.mpr (fun k : ℕ ↦ cellFreq_limit s k)
    filter_upwards [h] with ω hw
    exact fun k _ ↦ hw k
  have htailS := s.empiricalMean_tendsto_ae (f:=g) Measurable.of_discrete hg
  filter_upwards [hfreq,htailS] with ω hw htw
  let e (n : ℕ) (k : ℕ) := cellFreq (fun i : Fin n ↦ s.obs i ω) k
  have he : ∀ᶠ n in atTop, ∀ k∈F, e n k < (1+ε)*p k := by
    apply (eventually_all_finset F).mpr
    intro k hk
    exact (hw k hk).eventually (Iio_mem_nhds (by nlinarith [mul_pos hε (hp k)]))
  have hs' : Tendsto (fun n ↦ ∑ k∈F,e n k) atTop (𝓝 (∑ k∈F,p k)) :=
    tendsto_finsetSum F (fun k hk ↦ hw k hk)
  have hfreqSum := hs'.eventually (Ioi_mem_nhds hF)
  filter_upwards [he,hfreqSum,htw.eventually (Iio_mem_nhds hgm),eventually_gt_atTop (0:ℕ)]
    with n hn hnF htailn hn0
  intro q hqC
  let x : Fin n→ℕ := fun i ↦ s.obs i ω
  have hnp : 0<(n:ℝ) := Nat.cast_pos.mpr hn0
  by_cases hzero : ∃ i : Fin n, q (x i)=0
  · obtain ⟨i,hi⟩ := hzero
    rw [Finset.prod_eq_zero (Finset.mem_univ i) hi]
    exact Finset.prod_pos fun i _ ↦ hp _
  have hqpos (i : Fin n) : 0<q (x i) :=
    lt_of_le_of_ne (hq q hqC _).1 (fun h ↦ hzero ⟨i,h.symm⟩)
  have hlog (i : Fin n) : log (q (x i))-log (p (x i)) ≤
      (F:Set ℕ).indicator (fun k ↦ q k/p k-1) (x i)+g (x i) := by
    by_cases h : x i∈F
    · have he : x i∉Ici m := by simpa [F] using h
      rw [Set.indicator_of_mem h,show g (x i)=0 from Set.indicator_of_notMem he _,add_zero,
        ← log_div (hqpos i).ne' (hp _).ne']
      exact log_le_sub_one_of_pos (div_pos (hqpos i) (hp _))
    · have he : x i∈Ici m := by simpa [F] using h
      rw [Set.indicator_of_notMem h,show g (x i)= -log (p (x i)) from Set.indicator_of_mem he _,zero_add]
      have hh := log_nonpos (hqpos i).le (hq q hqC _).2
      linarith
  have hsum : (∑ i, (log (q (x i))-log (p (x i))))/n ≤
      (∑ k∈F,e n k*(q k/p k-1))+empiricalMean s g n ω := by
    have hh := Finset.sum_le_sum (fun i (_ : i∈Finset.univ) ↦ hlog i)
    rw [Finset.sum_add_distrib] at hh
    apply (div_le_div_of_nonneg_right hh hnp.le).trans_eq
    rw [add_div,← cellFreq_truncated_sum x F (fun k ↦ q k/p k-1)]
    congr 1
    unfold empiricalMean
    rw [smul_eq_mul,div_eq_inv_mul,Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ g (s.obs i ω))]
  have hratio : ∑ k∈F,e n k*(q k/p k)≤(1+ε)*(1-δ) := by
    calc
      _ ≤ ∑ k∈F, ((1+ε)*p k)*(q k/p k) := Finset.sum_le_sum fun k hk ↦
        mul_le_mul_of_nonneg_right (hn k hk).le (div_nonneg (hq q hqC k).1 (hp k).le)
      _ = (1+ε)*∑ k∈F,q k := by
        rw [Finset.mul_sum]
        apply Finset.sum_congr rfl
        intro k hk
        have hh : p k≠0 := (hp k).ne'
        field_simp [hh]
        try ring
      _ ≤ _ := mul_le_mul_of_nonneg_left (hs q hqC m) (by positivity)
  have hneg : (∑ i, (log (q (x i))-log (p (x i))))/n<0 := by
    simp_rw [mul_sub,mul_one] at hsum
    simp only [Finset.sum_sub_distrib] at hsum ⊢
    have he : ε*δ≥0 := mul_nonneg hε.le hδ.le
    dsimp [ε] at *
    nlinarith
  apply (strictMonoOn_log.lt_iff_lt (Finset.prod_pos (fun i _ ↦ hqpos i))
    (Finset.prod_pos (fun i _ ↦ hp (x i)))).mp
  rw [log_prod (fun i _ ↦ (hqpos i).ne'),log_prod (fun i _ ↦ (hp (x i)).ne'),← sub_lt_zero,← Finset.sum_sub_distrib]
  exact ((div_lt_iff₀ hnp).mp hneg).trans_eq (zero_mul _)

end Asymptotics.Lattice
end
