module

public import Asymptotics.Families.LocalRootExtended
import all Asymptotics.Families.LocalRootExtended

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.LocalRootExtended

variable {X : Type*} [MeasurableSpace X] {μ : Measure X}

/-- Outside the true support the ratio is defined as one; its value there
does not affect the true-law integral. This totalization makes parameter
continuity automatic wherever the truth density is zero. -/
noncomputable def densityRatio (f g : X → ℝ) (x : X) : ℝ :=
  if 0 < f x then Real.sqrt (g x/f x) else 1

theorem densityRatio_measurable {f g : X → ℝ} (hf : Measurable f) (hg : Measurable g) :
    Measurable (densityRatio f g) :=
  (Real.continuous_sqrt.measurable.comp (hg.div hf)).ite
    (measurableSet_lt measurable_const hf) measurable_const

theorem densityRatio_truth {f : X → ℝ} (x : X) : densityRatio f f x = 1 := by
  unfold densityRatio
  split_ifs with h
  · simp [h.ne']
  · rfl

/-- Normalization of the competing density gives a second moment at
most one, even with mass outside the truth support. No common-support
assumption occurs. -/
theorem densityRatio_second_moment {f g : X → ℝ}
    (hf : Measurable f) (hfn : ∀ x, 0 ≤ f x) (hgn : ∀ x, 0 ≤ g x)
    (hgi : Integrable g μ) (hgnorm : (∫ x, g x ∂μ) = 1) :
    Integrable (fun x ↦ (densityRatio f g x)^2)
      (μ.withDensity (fun x ↦ ENNReal.ofReal (f x))) ∧
    (∫ x, (densityRatio f g x)^2 ∂(μ.withDensity (fun x ↦ ENNReal.ofReal (f x)))) ≤ 1 := by
  let S := {x | 0 < f x}
  have hS : MeasurableSet S := measurableSet_lt measurable_const hf
  have he (x : X) : f x*(densityRatio f g x)^2 = S.indicator g x := by
    by_cases hx : 0 < f x
    · simp only [densityRatio,ite_eq_left hx,Real.sq_sqrt (div_nonneg (hgn x) hx.le)]
      rw [Set.indicator_of_mem (show x∈S from hx)]
      exact mul_div_cancel₀ _ hx.ne'
    · have hz : f x=0 := le_antisymm (le_of_not_gt hx) (hfn x)
      simp [densityRatio,hz,S]
  constructor
  · rw [integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (hfn _),smul_eq_mul]
    simp_rw [he]
    exact hgi.indicator hS
  · rw [integral_withDensity_eq_integral_toReal_smul hf.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (hfn _),smul_eq_mul]
    simp_rw [he,← hgnorm]
    exact integral_mono (hgi.indicator hS) hgi fun x ↦
      by
        by_cases hx : x∈S
        · simp [Set.indicator_of_mem hx]
        · simp [Set.indicator_of_notMem hx,hgn x]


/-- A common density envelope integrable against the base measure is
enough to get integrable square-root ratios under the truth law. -/
theorem densityRatio_integrable {f g : X → ℝ}
    (hf : Measurable f) (hg : Measurable g)
    (hfn : ∀ x, 0 ≤ f x) (hgn : ∀ x, 0 ≤ g x)
    (hfi : Integrable f μ) (hgi : Integrable g μ) :
    Integrable (densityRatio f g) (μ.withDensity (fun x ↦ ENNReal.ofReal (f x))) := by
  rw [integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (hfn _),smul_eq_mul]
  apply (hfi.add hgi).mono' (hf.mul (densityRatio_measurable hf hg)).aestronglyMeasurable
  filter_upwards [] with x
  have hr : 0 ≤ densityRatio f g x := by
    unfold densityRatio
    split_ifs
    · exact Real.sqrt_nonneg _
    · norm_num
  change ‖f x*densityRatio f g x‖ ≤ f x+g x
  rw [Real.norm_of_nonneg (mul_nonneg (hfn x) hr)]
  by_cases hx : 0 < f x
  · have hs : (densityRatio f g x)^2 = g x/f x := by
      rw [densityRatio,ite_eq_left hx,Real.sq_sqrt (div_nonneg (hgn x) hx.le)]
    have h := mul_nonneg hx.le (sq_nonneg (densityRatio f g x-1))
    have he : f x*(densityRatio f g x)^2=g x := by
      rw [hs]
      exact mul_div_cancel₀ _ hx.ne'
    change f x*densityRatio f g x ≤ f x+g x
    calc
      _ ≤ f x+f x*(densityRatio f g x)^2 := by nlinarith only [h, hx.le,hr, mul_nonneg hx.le hr]
      _ = _ := by rw [he]
  · have hz : f x=0 := le_antisymm (le_of_not_gt hx) (hfn x)
    simpa [hz] using hgn x


/-- For normalized densities, the ratio cannot be one almost everywhere
under the truth unless the densities coincide almost everywhere under
the base measure, including outside the truth support. -/
theorem densityRatio_ne_one {f g : X → ℝ}
    (hf : Measurable f) (hfn : ∀ x, 0 ≤ f x) (hgn : ∀ x, 0 ≤ g x)
    (hfi : Integrable f μ) (hgi : Integrable g μ)
    (hfnorm : (∫ x, f x ∂μ)=1) (hgnorm : (∫ x, g x ∂μ)=1)
    (hne : ¬ f =ᵐ[μ] g) :
    ¬ densityRatio f g =ᵐ[μ.withDensity (fun x ↦ ENNReal.ofReal (f x))] fun _ ↦ 1 := by
  intro h
  let S := {x | 0 < f x}
  have hS : MeasurableSet S := measurableSet_lt measurable_const hf
  have h' := (ae_withDensity_iff hf.ennreal_ofReal).mp h
  have hi : S.indicator g =ᵐ[μ] f := by
    filter_upwards [h'] with x hx
    by_cases hfx : 0 < f x
    · have he := hx (by exact ENNReal.ofReal_ne_zero_iff.mpr hfx)
      have hr : Real.sqrt (g x/f x)=1 := by simpa [densityRatio,hfx] using he
      have hs := Real.sq_sqrt (div_nonneg (hgn x) hfx.le)
      rw [hr,one_pow] at hs
      rw [Set.indicator_of_mem (show x∈S from hfx)]
      exact (eq_div_iff hfx.ne').mp hs |>.symm.trans (by ring)
    · have hz : f x=0 := le_antisymm (le_of_not_gt hfx) (hfn x)
      rw [Set.indicator_of_notMem (show x∉S from hfx),hz]
  have hsub : Integrable (fun x ↦ g x-S.indicator g x) μ :=
    hgi.sub (hgi.indicator hS)
  have hnn (x : X) : 0 ≤ g x-S.indicator g x := by
    by_cases hx : x∈S <;> simp [Set.indicator_of_mem,Set.indicator_of_notMem,hx,hgn x]
  have hs : (∫ x, g x-S.indicator g x ∂μ)=0 := by
    have he := integral_sub hgi (hgi.indicator hS)
    change (∫ x, g x-S.indicator g x ∂μ) = _ at he
    rw [he,integral_congr_ae hi,hgnorm,hfnorm,sub_self]
  have hz := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ hnn) hsub).mp hs
  apply hne
  filter_upwards [hi,hz] with x hx hz
  change g x-S.indicator g x=0 at hz
  linarith only [hx,hz]

/-- The extended-real log of a nonnegative density. -/
noncomputable def densityLog (f : ℝ) : EReal :=
  if 0 < f then (Real.log f:EReal) else ⊥

theorem densityLog_le_ratio {f g : X → ℝ} {x : X}
    (hf : 0 < f x) (hg : 0 ≤ g x) :
    densityLog (g x) ≤
      ((Real.log (f x)+2*(densityRatio f g x-1):ℝ):EReal) := by
  by_cases hg' : 0 < g x
  · have hdiv := div_pos hg' hf
    have hr : 0 < densityRatio f g x := by
      rw [densityRatio,ite_eq_left hf]
      exact Real.sqrt_pos.2 hdiv
    have he : Real.log (f x)+2*Real.log (densityRatio f g x)=Real.log (g x) := by
      rw [densityRatio,ite_eq_left hf,Real.log_sqrt hdiv.le,
        Real.log_div hg'.ne' hf.ne']
      ring
    rw [densityLog,ite_eq_left hg',← he]
    simpa only [ite_eq_left hr] using log_le_surrogate (Real.log (f x)) hr.le
  · simp [densityLog,hg']

/-- Compact separation in terms of normalized densities and an
integrable density envelope, rather than log-likelihood envelopes. -/
theorem compact_excludes_of_density {Ω Θ : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] [TopologicalSpace Θ]
    [SecondCountableTopology Θ] [FirstCountableTopology Θ]
    {f : X → Θ → ℝ} {p : Θ} {K A : Set Θ}
    [IsProbabilityMeasure (μ.withDensity (fun x ↦ ENNReal.ofReal (f x p)))]
    (s : IIDSample P (μ.withDensity (fun x ↦ ENNReal.ofReal (f x p))))
    (hA : IsCompact A) (hAK : A ⊆ K) (hp : p ∈ K) (hpA : p ∉ A)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ f x q))
    (hn : ∀ q ∈ K, ∀ x, 0 ≤ f x q)
    (hi : ∀ q ∈ K, Integrable (fun x ↦ f x q) μ ∧ (∫ x, f x q ∂μ)=1)
    (hc : ∀ x, ContinuousOn (f x) K)
    (hti : Integrable (fun x ↦ Real.log (f x p))
      (μ.withDensity (fun x ↦ ENNReal.ofReal (f x p))))
    {G : X → ℝ} (hGm : Measurable G) (hGn : ∀ x,0 ≤ G x)
    (hGi : Integrable G μ) (hG : ∀ x q, q ∈ K → f x q ≤ G x)
    (hne : ∀ q ∈ K, q ≠ p → ¬ (fun x ↦ f x p) =ᵐ[μ] fun x ↦ f x q) :
    ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (f x p)) (fun x q ↦ densityLog (f x q))) A δ := by
  let r (x : X) (q : Θ) := densityRatio (fun y ↦ f y p) (fun y ↦ f y q) x
  have hpos : ∀ᵐ x ∂(μ.withDensity (fun x ↦ ENNReal.ofReal (f x p))), 0 < f x p :=
    (ae_withDensity_iff (hm p hp).ennreal_ofReal).mpr
      (ae_of_all _ fun _ h ↦ ENNReal.ofReal_ne_zero_iff.mp h)
  apply compact_excludes s hA hAK hp hpA
    (Real.measurable_log.comp (hm p hp)) hti (r:=r)
    (fun x ↦ densityRatio_truth x)
    (fun q hq ↦ densityRatio_measurable (hm p hp) (hm q hq))
    (fun q hq ↦ densityRatio_integrable (hm p hp) (hm q hq) (hn p hp) (hn q hq)
      (hi p hp).1 (hi q hq).1)
    ?_ (densityRatio_integrable (hm p hp) hGm (hn p hp) hGn (hi p hp).1 hGi)
    ?_ (fun q hq ↦ densityRatio_second_moment (hm p hp) (hn p hp) (hn q hq)
      (hi q hq).1 (hi q hq).2)
    (fun q hq hqp ↦ densityRatio_ne_one (hm p hp) (hn p hp) (hn q hq)
      (hi p hp).1 (hi q hq).1 (hi p hp).2 (hi q hq).2 (hne q hq hqp)) ?_
  · intro x
    by_cases hx : 0 < f x p
    · simp only [r,densityRatio,ite_eq_left hx]
      exact Real.continuous_sqrt.comp_continuousOn ((hc x).div_const _)
    · simpa only [r,densityRatio,ite_eq_right hx] using (continuousOn_const :
        ContinuousOn (fun _ : Θ ↦ (1:ℝ)) K)
  · filter_upwards [hpos] with x hx
    intro q hq
    simp only [r,densityRatio,ite_eq_left hx]
    exact Real.sqrt_le_sqrt (div_le_div_of_nonneg_right (hG x q hq) hx.le)
  · filter_upwards [hpos] with x hx
    intro q hq
    change densityLog (f x q) ≤ ((Real.log (f x p)+2*(r x q-1):ℝ):EReal)
    exact densityLog_le_ratio (f:=fun y ↦ f y p) (g:=fun y ↦ f y q) hx (hn q hq x)

end Asymptotics.LocalRootExtended
end
