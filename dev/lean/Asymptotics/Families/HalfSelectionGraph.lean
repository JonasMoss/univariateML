module
public import Asymptotics.Families.HalfNormalSelectionReported

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HalfSelectionGraph
open UnivariateML.SkewLSGaussian (Φ cdf_pos cdf_lt_one cdf_continuous cdf_atTop cdf_atBot)

noncomputable def factor (d a x : ℝ) : ℝ :=
  if a=0 then (if d≤x then 1 else 0) else Φ ((x-d)/a)

theorem factor_bounds (d a x : ℝ) : 0≤factor d a x ∧ factor d a x≤1 := by
  unfold factor
  split
  · split <;> norm_num
  · exact ⟨(cdf_pos _).le,(cdf_lt_one _).le⟩

theorem factor_positive_width {ι : Type*} {l : Filter ι} {d a x : ι→ℝ}
    {D A X : ℝ} (hd : Tendsto d l (𝓝 D)) (ha : Tendsto a l (𝓝 A))
    (hx : Tendsto x l (𝓝 X)) (hA : A≠0) :
    Tendsto (fun n ↦ factor (d n) (a n) (x n)) l (𝓝 (factor D A X)) := by
  have h := cdf_continuous.continuousAt.tendsto.comp ((hx.sub hd).div ha hA)
  rw [factor,if_neg hA]
  apply h.congr'
  filter_upwards [ha.eventually_ne hA] with n hn
  simp [factor,hn,Function.comp_def]

theorem factor_crossed {ι : Type*} {l : Filter ι} {d a x : ι→ℝ} {D X : ℝ}
    (hd : Tendsto d l (𝓝 D)) (ha : Tendsto a l (𝓝 0))
    (hx : Tendsto x l (𝓝 X)) (han : ∀ᶠ n in l,0≤a n) (hXD : X<D) :
    Tendsto (fun n ↦ factor (d n) (a n) (x n)) l (𝓝 0) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  have hΦ := (Metric.tendsto_nhds.mp cdf_atBot) ε hε
  obtain ⟨M,hM⟩ := eventually_atBot.mp hΦ
  let δ := (D-X)/2
  have hδ : 0<δ := by dsimp [δ]; linarith
  have hgap := (hx.sub hd).eventually (Iio_mem_nhds (show X-D< -δ by dsimp [δ]; linarith))
  have hsmall := ha.eventually (Iio_mem_nhds (show 0<δ/(|M|+1) by positivity))
  filter_upwards [hgap,hsmall,han] with n hg hs hn
  change x n-d n< -δ at hg
  change a n<δ/(|M|+1) at hs
  by_cases hz : a n=0
  · simp [factor,hz,show ¬d n≤x n by linarith,hε]
  · have hp : 0<a n := lt_of_le_of_ne hn (Ne.symm hz)
    have hm : (x n-d n)/a n≤M := by
      apply (div_le_iff₀ hp).mpr
      have hh := (lt_div_iff₀ (show 0 < |M|+1 by positivity)).mp hs
      have he := mul_le_mul_of_nonneg_right (neg_abs_le M) hn
      nlinarith
    simpa [factor,hz] using hM _ hm

noncomputable def criterion {k : ℕ} (c : ℝ) (u : Fin k→ℝ) (p : ℝ×ℝ) : ℝ :=
  exp (c*p.1)*∏ i, factor p.1 p.2 (u i)

theorem criterion_nonneg {k : ℕ} (c : ℝ) (u : Fin k→ℝ) (p : ℝ×ℝ) :
    0≤criterion c u p := by
  exact mul_nonneg (exp_pos _).le (Finset.prod_nonneg fun i _ ↦ (factor_bounds _ _ _).1)

theorem product_le_one {k : ℕ} (u : Fin k→ℝ) (d a : ℝ) :
    (∏ i, factor d a (u i))≤1 := by
  exact Finset.prod_le_one₀ (fun i _ ↦ (factor_bounds d a (u i)).1) (fun i _ ↦ (factor_bounds d a (u i)).2)

theorem product_le_factor {k : ℕ} (u : Fin k→ℝ) (d a : ℝ) (i : Fin k) :
    (∏ j, factor d a (u j))≤factor d a (u i) := by
  rw [← Finset.mul_prod_erase _ _ (Finset.mem_univ i)]
  exact mul_le_of_le_one_right (factor_bounds _ _ _).1
    (Finset.prod_le_one₀ (fun j _ ↦ (factor_bounds d a (u j)).1) (fun j _ ↦ (factor_bounds d a (u j)).2))

theorem criterion_positive_width {ι : Type*} {l : Filter ι} {k : ℕ}
    {c : ι→ℝ} {u : ι→Fin k→ℝ} {p : ι→ℝ×ℝ} {C : ℝ} {U : Fin k→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hp : Tendsto p l (𝓝 P)) (hP : P.2≠0) :
    Tendsto (fun n ↦ criterion (c n) (u n) (p n)) l (𝓝 (criterion C U P)) := by
  exact (continuous_exp.continuousAt.tendsto.comp (hc.mul (continuous_fst.continuousAt.tendsto.comp hp))).mul
    (tendsto_finsetProd _ fun i _ ↦ factor_positive_width (continuous_fst.continuousAt.tendsto.comp hp) (continuous_snd.continuousAt.tendsto.comp hp) (hu i) hP)

/-- The hard selection criterion is upper-semicontinuous even under
moving marks. In the crossed case a single factor controls the entire
product, so no logarithm of zero is needed. -/
theorem graph_upper {ι : Type*} {l : Filter ι} {k : ℕ}
    {c : ι→ℝ} {u : ι→Fin k→ℝ} {p : ι→ℝ×ℝ} {C : ℝ} {U : Fin k→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hp : Tendsto p l (𝓝 P)) (hn : ∀ᶠ n in l,0≤(p n).2) :
    ∀ ε>0,∀ᶠ n in l,criterion (c n) (u n) (p n)<criterion C U P+ε := by
  intro ε hε
  by_cases hP : P.2=0
  · by_cases hU : ∀ i,P.1≤U i
    · have he : criterion C U P=exp (C*P.1) := by simp [criterion,factor,hP,hU]
      rw [he]
      have h := (continuous_exp.continuousAt.tendsto.comp (hc.mul (continuous_fst.continuousAt.tendsto.comp hp))).eventually
        (Iio_mem_nhds (show exp (C*P.1)<exp (C*P.1)+ε by linarith))
      filter_upwards [h] with n hn'
      exact (mul_le_of_le_one_right (exp_pos _).le (product_le_one _ _ _)).trans_lt hn'
    · push_neg at hU
      obtain ⟨i,hi⟩ := hU
      have he : criterion C U P=0 := by
        unfold criterion
        rw [Finset.prod_eq_zero (Finset.mem_univ i) (show factor P.1 P.2 (U i)=0 by simp [factor,hP,not_le.mpr hi]),mul_zero]
      rw [he,zero_add]
      have hf := factor_crossed (continuous_fst.continuousAt.tendsto.comp hp) (hP ▸ (continuous_snd.continuousAt.tendsto.comp hp)) (hu i) hn hi
      have h := (continuous_exp.continuousAt.tendsto.comp (hc.mul (continuous_fst.continuousAt.tendsto.comp hp))).mul hf
      rw [mul_zero] at h
      filter_upwards [h.eventually (Iio_mem_nhds hε)] with n hn'
      exact (mul_le_mul_of_nonneg_left (product_le_factor _ _ _ i) (exp_pos _).le).trans_lt hn'
  · exact (criterion_positive_width hc hu hp hP).eventually (Iio_mem_nhds (by linarith))

def box (R : ℝ) : Set (ℝ×ℝ) := Icc 0 R ×ˢ Icc 0 R

/-- At a feasible hard endpoint the recovery trial shifts the join inward
by an arbitrarily small amount. This preserves all positive mark factors
even under moving contacts. -/
theorem graph_recovery {ι : Type*} {l : Filter ι} {k : ℕ}
    {c : ι→ℝ} {u : ι→Fin k→ℝ} {C R : ℝ} {U : Fin k→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hU : ∀ i,0<U i) (hP : P∈box R) :
    ∀ ε>0,∃ q∈box R,∀ᶠ n in l,criterion C U P-ε<criterion (c n) (u n) q := by
  intro ε hε
  by_cases hzero : P.2=0
  · by_cases hgood : ∀ i,P.1≤U i
    · have he : criterion C U P=exp (C*P.1) := by simp [criterion,factor,hzero,hgood]
      rw [he]
      have hP0 : 0≤P.1 := hP.1.1
      have hPR : P.1≤R := hP.1.2
      have hR : 0≤R := hP0.trans hPR
      have hcont : ContinuousAt (fun r : ℝ ↦ exp (C*r)) P.1 := by fun_prop
      obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp (hcont (Ioi_mem_nhds
        (show exp (C*P.1)-ε<exp (C*P.1) by linarith)))
      let d := max 0 (P.1-δ/2)
      have hd : 0≤d := le_max_left _ _
      have hdP : d≤P.1 := max_le hP0 (by linarith)
      have hdlt : ∀ i,d<U i := by
        intro i
        exact max_lt (hU i) (by linarith [hgood i])
      have hdist : dist d P.1<δ := by
        rw [Real.dist_eq,abs_of_nonpos (sub_nonpos.mpr hdP)]
        dsimp [d]
        linarith [le_max_right (0:ℝ) (P.1-δ/2)]
      have ht : exp (C*P.1)-ε<exp (C*d) := hδ' hdist
      refine ⟨(d,0),⟨⟨hd,hdP.trans hPR⟩,⟨le_rfl,hR⟩⟩,?_⟩
      have hall : ∀ᶠ n in l,∀ i,d<u n i :=
        Filter.eventually_all.mpr (fun i ↦ (hu i).eventually (Ioi_mem_nhds (hdlt i)))
      have hlim : Tendsto (fun n ↦ exp (c n*d)) l (𝓝 (exp (C*d))) :=
        continuous_exp.continuousAt.tendsto.comp (hc.mul_const d)
      filter_upwards [hall,hlim.eventually (Ioi_mem_nhds ht)] with n hn hn'
      simpa [criterion,factor,fun i ↦ (hn i).le] using hn'
    · push_neg at hgood
      obtain ⟨i,hi⟩ := hgood
      have hz : criterion C U P=0 := by
        unfold criterion
        rw [Finset.prod_eq_zero (Finset.mem_univ i)
          (show factor P.1 P.2 (U i)=0 by simp [factor,hzero,not_le.mpr hi]),mul_zero]
      exact ⟨P,hP,Eventually.of_forall fun n ↦ by rw [hz]; linarith [criterion_nonneg (c n) (u n) P]⟩
  · refine ⟨P,hP,?_⟩
    exact (criterion_positive_width hc hu tendsto_const_nhds hzero).eventually
      (Ioi_mem_nhds (by linarith))

/-- Deterministic graph argmax for moving finite selection configurations.
This includes the hard endpoint itself, rather than assuming a uniform
continuous log-criterion at zero transition width. -/
theorem graph_argmax {ι : Type*} {l : Filter ι} [NeBot l] {k : ℕ}
    {c : ι→ℝ} {u : ι→Fin k→ℝ} {p : ι→ℝ×ℝ} {err : ι→ℝ}
    {C R : ℝ} {U : Fin k→ℝ} {P : ℝ×ℝ}
    (hc : Tendsto c l (𝓝 C)) (hu : ∀ i,Tendsto (fun n ↦ u n i) l (𝓝 (U i)))
    (hp : Tendsto p l (𝓝 P)) (he : Tendsto err l (𝓝 0))
    (hU : ∀ i,0<U i) (hP : P∈box R)
    (hfit : ∀ᶠ n in l,p n∈box R ∧ ∀ q∈box R,
      criterion (c n) (u n) q ≤ criterion (c n) (u n) (p n)+err n) :
    IsMaxOn (criterion C U) (box R) P := by
  intro q hq
  by_contra! hbad
  change ¬criterion C U q≤criterion C U P at hbad
  have hstrict := lt_of_not_ge hbad
  let ε := (criterion C U q-criterion C U P)/4
  have hε : 0<ε := by dsimp [ε]; linarith
  obtain ⟨z,hz,hz'⟩ := graph_recovery hc hu hU hq ε hε
  have hn : ∀ᶠ n in l,0≤(p n).2 := hfit.mono fun n h ↦ h.1.2.1
  have hup := graph_upper hc hu hp hn ε hε
  have herr := he.eventually (Iio_mem_nhds hε)
  obtain ⟨n,hn,hn',hn'',hn'''⟩ := (hfit.and (hz'.and (hup.and herr))).exists
  have h := hn.2 z hz
  dsimp [ε] at hn' hn'' hn'''
  linarith

#print axioms graph_argmax
#print axioms graph_recovery
#print axioms graph_upper
end Asymptotics.HalfSelectionGraph
end
