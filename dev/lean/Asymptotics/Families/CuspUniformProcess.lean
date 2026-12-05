module

public import Asymptotics.Families.CuspChaining

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Metric ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Chaining

variable {Ω T : Type*} [MeasurableSpace Ω] [MetricSpace T] [CompactSpace T]
    {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform smallness on a compact index set follows from pointwise
smallness and a uniform Kolmogorov bound. This is stated in outer
probability, so no uncountable measurability assumption is needed. -/
theorem uniform_small_of_kolmogorov {G : ℕ → T → Ω → ℝ}
    {c : ℝ≥0∞} (hc : c<∞) {d q : ℝ}
    (hcover : HasCoveringExponent (Set.univ : Set T) c d) (hd : 0<d) (hq : d<q)
    (M : ℝ≥0) (hG : ∀ᶠ n in atTop, IsAEKolmogorovProcess (G n) P 2 q M)
    (hcont : ∀ n w, Continuous (fun t ↦ G n t w))
    (hpoint : ∀ t, TendstoInMeasure P (fun n ↦ G n t) atTop (fun _ ↦ 0))
    (ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P {w | ∃ t, ε≤|G n t w|}) atTop (𝓝 0) := by
  classical
  let β : ℝ≥0 := ⟨(q-d)/4, by linarith⟩
  have hβ : 0<β := by exact_mod_cast (show 0<(q-d)/4 by linarith)
  have hβ' : (β:ℝ)<(q-d)/2 := by change (q-d)/4<(q-d)/2; linarith
  let C := (M:ℝ≥0∞)*constL c d 2 q β
  have hC : C≠∞ := (ENNReal.mul_lt_top ENNReal.coe_lt_top
    (constL_lt_top hc.ne hd (by norm_num) hq hβ')).ne
  let τ := ENNReal.ofReal (ε/2)^2
  have hτ : τ≠0 := by dsimp [τ]; simp [not_le_of_gt (half_pos hε)]
  have hτ' : τ≠∞ := by dsimp [τ]; exact ENNReal.pow_ne_top ENNReal.ofReal_ne_top
  have hβ2 : 0<(β:ℝ)*2 := by positivity
  refine tendsto_order.2 ⟨fun u hu ↦ Eventually.of_forall fun _ ↦ hu.trans_le bot_le,?_⟩
  intro η hη
  let η' := min 1 η/2
  have hη' : 0<η' := ENNReal.div_pos (lt_min (by norm_num) hη).ne' (by norm_num)
  have hη't : η'≠∞ := by dsimp [η']; exact ENNReal.div_ne_top (lt_of_le_of_lt (min_le_left _ _) (by norm_num)).ne (by norm_num)
  have hηle : η'+η'≤η := by
    rw [← two_mul]
    exact (show 2*η'=min 1 η by dsimp [η']; rw [mul_comm,ENNReal.div_mul_cancel (by norm_num) (by norm_num)]).le.trans (min_le_right _ _)
  let F (r : ℝ) := (ENNReal.ofReal r)^((β:ℝ)*2)*C/τ
  have hFc : Continuous F := (ENNReal.continuous_div_const _ hτ).comp
    ((ENNReal.continuous_mul_const hC).comp
      (ENNReal.continuous_rpow_const.comp ENNReal.continuous_ofReal))
  have hF0 : F 0=0 := by simp [F,ENNReal.zero_rpow_of_pos hβ2]
  obtain ⟨r,hr,hmem⟩ := Metric.mem_nhds_iff.mp
    (hFc.continuousAt (x:=0) (show Iio η' ∈ 𝓝 (F 0) by rw [hF0]; exact Iio_mem_nhds hη'))
  let δ : ℝ := r/2
  have hδ : 0<δ := by dsimp [δ]; positivity
  have hsmall : F δ<η' := hmem (by simp [Metric.mem_ball,δ,abs_of_pos hr]; linarith)
  obtain ⟨S,hS,hcoverS⟩ := Metric.totallyBounded_iff.mp
    (isCompact_univ.totallyBounded : TotallyBounded (Set.univ : Set T)) δ hδ
  let s := hS.toFinset
  let A (n : ℕ) (t : T) : Set Ω := {w | ε/2≤|G n t w|}
  have hA (t : T) : Tendsto (fun n ↦ P (A n t)) atTop (𝓝 0) := by
    simpa [A,Real.dist_eq] using (tendstoInMeasure_iff_dist.mp (hpoint t) (ε/2) (half_pos hε))
  have hFin (l : Finset T) : Tendsto (fun n ↦ P (⋃ t ∈ l,A n t)) atTop (𝓝 0) := by
    induction l using Finset.induction_on with
    | empty => simp
    | @insert t l ht ih =>
      simp only [Finset.set_biUnion_insert]
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (by simpa using (hA t).add ih) (Eventually.of_forall fun _ ↦ bot_le)
      exact Eventually.of_forall fun n ↦ measure_union_le _ _
  filter_upwards [hG,(hFin s).eventually (Iio_mem_nhds hη')] with n hn hfin
  let δ' : ℝ≥0 := ⟨δ,hδ.le⟩
  let B (w : Ω) := ⨆ (t : T) (u : {u : T // edist t u≤δ'}),
      edist (G n t w) (G n u w)^ (2:ℝ)
  have hB : AEMeasurable B P := continuous_process_modulus_aemeasurable hn (hcont n) δ' 2
  have hBound : (∫⁻ w,B w ∂P)≤(δ':ℝ≥0∞)^((β:ℝ)*2)*C :=
    continuous_process_modulus_bound_power hcover hd hq hβ hn (hcont n) δ'
  have hBtail : P {w | τ≤B w}<η' := by
    calc
      _ ≤ (∫⁻ w,B w ∂P)/τ := meas_ge_le_lintegral_div hB hτ hτ'
      _ ≤ F δ := by
        apply ENNReal.div_le_div _ le_rfl
        rw [← ENNReal.ofReal_coe_nnreal] at hBound
        exact hBound
      _ < _ := hsmall
  have hsub : {w | ∃ t, ε≤|G n t w|} ⊆ (⋃ t∈s,A n t) ∪ {w | τ≤B w} := by
    intro w hw
    obtain ⟨t,ht⟩ := hw
    have htC := hcoverS (mem_univ t)
    simp only [mem_iUnion] at htC
    obtain ⟨u,hu,hut⟩ := htC
    have hu' : u∈s := hS.mem_toFinset.mpr hu
    by_cases hAu : w∈A n u
    · exact Or.inl (mem_iUnion.mpr ⟨u,mem_iUnion.mpr ⟨hu',hAu⟩⟩)
    · right
      have hAu' : |G n u w|<ε/2 := lt_of_not_ge hAu
      have H := abs_sub_abs_le_abs_sub (G n t w) (G n u w)
      have he : ε/2≤|G n t w-G n u w| := by linarith
      have hdist : edist t u≤δ' := by
        rw [edist_dist,← ENNReal.ofReal_coe_nnreal]
        exact ENNReal.ofReal_le_ofReal (le_of_lt hut)
      apply (show τ≤edist (G n t w) (G n u w)^(2:ℝ) by
        rw [edist_dist,Real.dist_eq,ENNReal.rpow_ofNat]
        exact pow_le_pow_left' (ENNReal.ofReal_le_ofReal he) 2).trans
      exact le_iSup_of_le t (le_iSup_of_le ⟨u,hdist⟩ le_rfl)
  have hM : P {w | ∃ t, ε≤|G n t w|} ≤ P (⋃ t∈s,A n t)+P {w | τ≤B w} :=
    (measure_mono hsub).trans (measure_union_le _ _)
  exact hM.trans_lt ((ENNReal.add_lt_add hfin hBtail).trans_le hηle)

end Asymptotics.Chaining
end
