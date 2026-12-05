module

public import Asymptotics.Confine.Basic
public import Asymptotics.Families.FrechetMajorantComparison
import Asymptotics.Local.MovingSupport
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section
open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.LocalRootExtended

variable {X Ω Θ : Type*} [MeasurableSpace X] [MeasurableSpace Ω]
  {ν : Measure X} [IsProbabilityMeasure ν] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Strict Hellinger separation also applies when the likelihood ratio
loses mass outside the support of the truth. -/
theorem ratio_integral_lt_one {r : X → ℝ}
    (hi : Integrable r ν) (hi₂ : Integrable (fun x ↦ r x ^ 2) ν)
    (hn : (∫ x, r x ^ 2 ∂ν) ≤ 1)
    (hne : ¬ r =ᵐ[ν] fun _ ↦ 1) :
    (∫ x, r x ∂ν) < 1 := by
  have hsq : Integrable (fun x ↦ (r x-1)^2) ν := by
    refine ((hi₂.sub (hi.const_mul 2)).add (integrable_const 1)).congr
      (ae_of_all _ fun x ↦ ?_)
    change r x^2-2*r x+1=(r x-1)^2
    ring
  have he (x : X) : (r x-1)^2=r x^2-2*r x+1 := by ring
  have hs : (∫ x, (r x-1)^2 ∂ν) =
      (∫ x, r x^2 ∂ν)-2*(∫ x, r x ∂ν)+1 := by
    simp_rw [he]
    have h := integral_add (hi₂.sub (hi.const_mul 2)) (integrable_const (1:ℝ))
    change (∫ x, r x^2-2*r x+1 ∂ν) = _ at h
    rw [h]
    change (∫ x, r x^2-2*r x ∂ν)+(∫ _ : X, (1:ℝ) ∂ν) = _
    have h' := integral_sub hi₂ (hi.const_mul 2)
    change (∫ x, r x^2-2*r x ∂ν) = _ at h'
    rw [h']
    simp only [integral_const,probReal_univ,one_smul]
    rw [show (∫ x, 2*r x ∂ν) = 2*∫ x, r x ∂ν from integral_const_mul _ _]
  have hpos : 0 < ∫ x, (r x-1)^2 ∂ν := by
    apply lt_of_le_of_ne' (integral_nonneg fun x ↦ sq_nonneg _)
    intro hz
    have hae := (integral_eq_zero_iff_of_nonneg_ae
      (ae_of_all _ fun x ↦ sq_nonneg (r x-1)) hsq).mp hz
    apply hne
    filter_upwards [hae] with x hx
    change (r x-1)^2 = 0 at hx
    nlinarith
  linarith

/-- Real surrogate for the log likelihood, including zero density.
The value of the extended log at zero is bottom, not Real.log 0. -/
noncomputable def surrogate (t : X → ℝ) (r : X → Θ → ℝ) (x : X) (q : Θ) :=
  t x + 2*(r x q-1)

theorem log_le_surrogate (t : ℝ) {r : ℝ} (_hr : 0 ≤ r) :
    (if 0 < r then ((t+2*Real.log r : ℝ):EReal) else ⊥) ≤
      ((t+2*(r-1):ℝ):EReal) := by
  split_ifs with h
  · apply EReal.coe_le_coe_iff.mpr
    linarith [Real.log_le_sub_one_of_pos h]
  · exact bot_le

variable [TopologicalSpace Θ] [SecondCountableTopology Θ] [FirstCountableTopology Θ]

/-- Compact extended-log exclusion using a common integrable upper
envelope for square-root ratios, which can vanish on lost support. -/
theorem compact_excludes (s : IIDSample P ν) {t : X → ℝ}
    {L : X → Θ → EReal} {r : X → Θ → ℝ} {p : Θ} {K A : Set Θ}
    (hA : IsCompact A) (hAK : A ⊆ K) (hp : p ∈ K) (hpA : p ∉ A)
    (ht : Measurable t) (hti : Integrable t ν)
    (hr : ∀ x, r x p = 1)
    (hm : ∀ q ∈ K, Measurable (fun x ↦ r x q))
    (hi : ∀ q ∈ K, Integrable (fun x ↦ r x q) ν)
    (hc : ∀ x, ContinuousOn (r x) K)
    {g : X → ℝ} (hgi : Integrable g ν)
    (hg : ∀ᵐ x ∂ν, ∀ q ∈ K, r x q ≤ g x)
    (hn : ∀ q ∈ K, Integrable (fun x ↦ r x q ^ 2) ν ∧
      (∫ x, r x q ^ 2 ∂ν) ≤ 1)
    (hne : ∀ q ∈ K, q ≠ p → ¬ (fun x ↦ r x q) =ᵐ[ν] fun _ ↦ 1)
    (hdom : ∀ᵐ x ∂ν, ∀ q ∈ K, L x q ≤ (surrogate t r x q : EReal)) :
    ∃ δ > 0, Excludes P (extendedMeanGap s t L) A δ := by
  let R := surrogate t r
  have hR : (fun x ↦ R x p) = t := by
    funext x
    simp [R,surrogate,hr]
  have hRm (q : Θ) (hq : q ∈ K) : Measurable (fun x ↦ R x q) :=
    ht.add (((hm q hq).sub_const 1).const_mul 2)
  have hRi (q : Θ) (hq : q ∈ K) : Integrable (fun x ↦ R x q) ν :=
    hti.add (((hi q hq).sub (integrable_const 1)).const_mul 2)
  have hRc (x : X) : ContinuousOn (R x) K :=
    continuousOn_const.add (((hc x).sub continuousOn_const).const_mul 2)
  have hgap (q : Θ) (hq : q ∈ K) (hqp : q ≠ p) :
      (∫ x, R x q ∂ν) < ∫ x, R x p ∂ν := by
    have hh := ratio_integral_lt_one (hi q hq) (hn q hq).1 (hn q hq).2 (hne q hq hqp)
    rw [hR]
    change (∫ x, t x+2*(r x q-1) ∂ν) < _
    have ha := integral_add hti (((hi q hq).sub (integrable_const 1)).const_mul 2)
    change (∫ x, t x+2*(r x q-1) ∂ν) = _ at ha
    rw [ha]
    change (∫ x, t x ∂ν)+(∫ x, 2*(r x q-1) ∂ν) < _
    rw [integral_const_mul]
    have hb := integral_sub (hi q hq) (integrable_const (1:ℝ))
    change (∫ x, r x q-1 ∂ν) = _ at hb
    rw [hb]
    simp only [integral_const,probReal_univ,one_smul]
    linarith
  obtain ⟨δ,hδ,hE⟩ := compact_excludes_of_continuous s hA hAK hpA
    (hRm p hp) (hRi p hp) hRm hRi hRc
    (fun z _ ↦ ⟨univ,fun x ↦ t x+2*(g x-1),isOpen_univ,mem_univ z,
      hti.add ((hgi.sub (integrable_const 1)).const_mul 2),by
        filter_upwards [hg] with x hx
        intro q hq
        change t x+2*(r x q-1) ≤ _
        linarith [hx q hq.1]⟩) hgap
  have he : Excludes P (fun n w q ↦ empiricalMean s t n w -
      empiricalMean s (fun x ↦ R x q) n w) A δ := by
    obtain ⟨G,hG,hb⟩ := hE
    refine ⟨G,hG,?_⟩
    intro n w hw q hq
    have hh := hb n w hw q hq
    unfold meanGap at hh
    rw [hR] at hh
    exact hh
  exact ⟨min δ (1/2),lt_min hδ (by norm_num),
    he.extended_of_dom s (by
      filter_upwards [hdom] with x hx
      exact fun q hq ↦ hx q (hAK hq))⟩


/-- Compact consistency of extended-log near maximizers. Only compact
separation is used: no likelihood bound outside the neighbourhood is needed. -/
theorem consistent_of_exclusion {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {μ : Measure ℝ} (s : IIDSample P μ) {t : ℝ → ℝ}
    {L : ℝ → E → EReal} {K : Set E} {p : E} (hp : p ∈ K)
    (ht : ∀ᵐ x ∂μ, L x p = (t x : EReal))
    (hsep : ∀ ε > (0:ℝ), ∃ δ > 0, Excludes P (extendedMeanGap s t L)
      (K ∩ {q | ε ≤ dist q p}) δ)
    (m : EstimatorSequence Ω E) (slack : ℕ → Ω → ℝ)
    (hs0 : ∀ n w, 0 ≤ slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hf : Frechet.ExtendedNearMaximizes s L K m slack) :
    Consistent P m.estimate p := by
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈K ∧ ∀ q∈K,
    (∑ i∈Finset.range n,L (s.obs i w) q)≤
      (∑ i∈Finset.range n,L (s.obs i w) (m.estimate n w))+(slack n w:EReal)}
  let T : Set Ω := {w | ∀ i : ℕ, L (s.obs i w) p = (t (s.obs i w):EReal)}
  have hTae : ∀ᵐ w ∂P, w ∈ T := by
    apply ae_all_iff.mpr
    intro i
    have h := ht
    rw [← (s.law i).map_eq] at h
    exact ae_of_ae_map (s.law i).aemeasurable h
  have hT : P Tᶜ = 0 := mem_ae_iff.mp hTae
  apply consistent_of_positive_excludes m (K:=K)
    (C:=extendedMeanGap s t L) (domain:=K) (slack:=slack) ?_ hsep hs ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hf
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hF
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    calc
      _ ≤ P ((F n)ᶜ ∪ Tᶜ) := by
        apply measure_mono
        intro w hw
        by_contra h
        have hF' : w ∈ F n := by simpa using fun hh : w ∉ F n ↦ h (Or.inl hh)
        have hT' : w ∈ T := by simpa using fun hh : w ∉ T ↦ h (Or.inr hh)
        have he := hF'.2 p hp
        have hsum : (∑ i∈Finset.range n,L (s.obs i w) p) =
            ((∑ i∈Finset.range n,t (s.obs i w)):ℝ) := by
          rw [Frechet.coe_sum_ereal]
          exact Finset.sum_congr rfl fun i _ ↦ hT' i
        rw [hsum] at he
        apply hw
        refine ⟨hF'.1,?_⟩
        apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
        apply he.trans
        apply add_le_add_right
        apply EReal.coe_le_coe_iff.mpr
        have hnR : (1:ℝ)≤n := by exact_mod_cast hn
        nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]
      _ ≤ P (F n)ᶜ + P Tᶜ := measure_union_le _ _
      _ = P (F n)ᶜ := by rw [hT,add_zero]


/-- A polynomial edge probability of exponent greater than two permits
a deterministic neighbourhood wider than the root-n scale, with all
observations separated from the edge with probability tending to one. -/
theorem polynomial_clearance {μ : Measure ℝ} (s : IIDSample P μ)
    {p α β C : ℝ} (hC : 0 ≤ C) (hβ : 0 < β) (hαβ : 1 < β*α)
    (hβ2 : β < 1/2)
    (hb : ∀ t > (0:ℝ), μ (Iic (p+t)) ≤ ENNReal.ofReal (C*t^α)) :
    ∃ a : ℕ → ℝ, (∀ n, 0 < a n) ∧ Tendsto a atTop (𝓝 0) ∧
      Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)*a n) atTop atTop ∧
      Tendsto (fun n ↦ P {w | ∃ i : Fin n, s.obs i w ≤ p+a n}) atTop (𝓝 0) := by
  let a : ℕ → ℝ := fun n ↦ ((n:ℝ)+1)^(-β)
  have hn : Tendsto (fun n : ℕ ↦ (n:ℝ)+1) atTop atTop :=
    tendsto_atTop_add_const_right _ (1:ℝ) tendsto_natCast_atTop_atTop
  have ha (n : ℕ) : 0 < a n := Real.rpow_pos_of_pos (by positivity) _
  refine ⟨a,ha,(tendsto_rpow_neg_atTop hβ).comp hn,?_,?_⟩
  · have H := ((tendsto_rpow_atTop (by linarith : 0<(1/2:ℝ)-β)).comp hn).const_mul_atTop
        (show 0<(1/2:ℝ) by norm_num)
    refine tendsto_atTop_mono' _ ?_ H
    filter_upwards [eventually_ge_atTop (1:ℕ)] with n hn
    have hn' : 0<(n:ℝ)+1 := by positivity
    have hn'' : (1:ℝ)≤n := by exact_mod_cast hn
    have hsq : (1/2:ℝ)*Real.sqrt ((n:ℝ)+1)≤Real.sqrt (n:ℝ) := by
      apply (sq_le_sq₀ (by positivity) (Real.sqrt_nonneg _)).mp
      rw [mul_pow,Real.sq_sqrt hn'.le,Real.sq_sqrt (Nat.cast_nonneg _)]
      nlinarith
    change (1/2:ℝ)*((n:ℝ)+1)^(1/2-β)≤Real.sqrt (n:ℝ)*a n
    rw [show (1/2:ℝ)-β=(1/2:ℝ)+ -β by ring,Real.rpow_add hn',← Real.sqrt_eq_rpow]
    unfold a
    exact (mul_assoc _ _ _).symm.le.trans
      (mul_le_mul_of_nonneg_right hsq (by positivity))
  · have hlim : Tendsto (fun n : ℕ ↦ C*((n:ℝ)+1)^(-(β*α-1))) atTop (𝓝 0) := by
      simpa using ((tendsto_rpow_neg_atTop (sub_pos.mpr hαβ)).comp hn).const_mul C
    have H : Tendsto (fun n : ℕ ↦ ENNReal.ofReal (C*((n:ℝ)+1)^(-(β*α-1)))) atTop (𝓝 0) := by
      simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp hlim
    apply MovingSupport.clearance_failure_tendsto s (fun n ↦ Iic (p+a n))
      (fun _ ↦ measurableSet_Iic)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ ?_
    have hn' : 0<(n:ℝ)+1 := by positivity
    calc
      _ ≤ (n:ℝ≥0∞)*ENNReal.ofReal (C*(a n)^α) := mul_le_mul_of_nonneg_left (hb _ (ha n)) bot_le
      _ = ENNReal.ofReal ((n:ℝ)*(C*(a n)^α)) := by
        rw [← ENNReal.ofReal_natCast n,← ENNReal.ofReal_mul (Nat.cast_nonneg n)]
      _ ≤ _ := by
        apply ENNReal.ofReal_le_ofReal
        unfold a
        rw [← Real.rpow_mul hn'.le]
        calc
          _ ≤ ((n:ℝ)+1)*(C*((n:ℝ)+1)^(-β*α)) :=
            mul_le_mul_of_nonneg_right (by linarith) (by positivity)
          _ = C*((n:ℝ)+1)^(-(β*α-1)) := by
            rw [mul_left_comm, mul_comm ((n:ℝ)+1), ← Real.rpow_add_one hn'.ne']
            congr 2
            ring

end Asymptotics.LocalRootExtended
end
