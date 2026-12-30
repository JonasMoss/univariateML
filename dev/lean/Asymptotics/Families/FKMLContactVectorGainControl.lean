module

public import Asymptotics.Families.FKMLContactVectorGain
public import Asymptotics.Families.FKMLContactSliceMax
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML contact gains at all free subsets

The retreated fit bounds the likelihood from above. A feasible perturbation
of the projected score bounds it from below. Only moving endpoints collect
a spacing contribution.

## Deviations
Canonical left contact, regular opposite shape including minus one.
Correct holds, including the fully specified null.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact.Vector

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t ε : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

def gainValue (t : ℝ) (f : Free) (u : ℝ × V) :=
  (if active f then u.1 else 0) / 2 - cost t u.2 (optimum t f u.2)

theorem gain_continuous (ht : t ∈ Ico (-1:ℝ) (1/2)) (f : Free) :
    Continuous (gainValue t f) := by
  have hc := continuous_optimum t f
  unfold gainValue
  simp only [cost_eq (moments ht), criterion]
  cases active f <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop

set_option maxHeartbeats 1800000 in
theorem gain_control (ht : t ∈ Ico (-1:ℝ) (1/2)) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q)
    {G : ℕ → Ω → ℝ} (hG : ∀ n, AEMeasurable (G n) P)
    (heq : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = gapGain s t Q n w) (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |G i.1 i.2 -
      gainValue t f (spacing s t i.1 i.2, normalizedScore s (scores t) i.1 i.2)| < ε := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨ht.1, by linarith [ht.2]⟩
  have hx := local_error s ht hm h
  have hfl := local_limit s ht hm hx
  have hz := (moments ht).clt s
  apply highProbability_of_bounded (boundedInProbability_of_limit hfl)
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit hz)
  intro B hB
  let η := ε / 6
  have hη : 0 < η := by unfold η; positivity
  let D := R+2
  have hD : 0 < D := by unfold D; positivity
  obtain ⟨δ, hδ, hcost⟩ := cost_change ht hB (show 0 < η/(1+D^2) by positivity)
  have hδ' : 0 < min δ 1 := by positivity
  have herr : ∀ᶠ i in highProbability P,
      ‖localFit s t f Q i.1 i.2 - optimum t f (normalizedScore s (scores t) i.1 i.2)‖ <
        min δ 1 := by
    simpa only [highProbability_iff, not_lt, sub_zero] using
      tendstoInMeasure_iff_norm.mp hx _ hδ'
  obtain ⟨_, _, hfit⟩ := fit s ht hm h
  have hgood := herr.and (hfit.and ((sample s ht).and
    ((fixed_nonneg s ht').and (trial_support s (f:=f) ht hD))))
  have htop := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
  have hlim : Tendsto (fun n : ℕ ↦ R/√(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop htop
  have hsmall : Tendsto (fun n : ℕ ↦ R/(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop tendsto_natCast_atTop_atTop
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hg := (gain_continuous ht f).measurable.comp_aemeasurable
      ((joint_limit ht s).forall_aemeasurable n)
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le (hz.forall_aemeasurable n).norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hfl.forall_aemeasurable n).norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt ((hG n).sub hg).norm aemeasurable_const))
  filter_upwards [heq, sample_interior s, shifted_expansion s ht hD hη,
    shift_window s ht' hR (show 0 < η/R by positivity)] with w hg hp hshift htrans
  filter_upwards [hg, hshift, htrans, margin_cost_small.eventually (ge_mem_nhds hη),
    htop.eventually (adjust_trial (f:=f) ht (show 0 < R+1 by positivity)),
    hlim.eventually (ge_mem_nhds hδ'),hsmall.eventually_lt_const (by norm_num : (0:ℝ)<1/2),
    eventually_ge_atTop 3] with n hn hs htr hmargin htrial hlim' hs' hn₃ hdata hZ hpair
  obtain ⟨he, ⟨_, hxa, _, hmax⟩, hu', hmfix, hpos⟩ := hdata
  let m := anchor s t f n w
  let M := sampleMin (leftGaps s 1 t) n w
  let x := fitCoord t (witness s t f n w (Q n w))
  let X := localFit s t f Q n w
  let Z := normalizedScore s (scores t) n w
  let v := optimum t f Z
  let r := √(n:ℝ)
  have hn₀ : 0 < n := by omega
  have hn' : (0:ℝ) < n := by positivity
  have hr : 0 < r := by unfold r; positivity
  have hX : ‖X‖ ≤ R := (norm_snd_le _).trans hpair
  have hM : (n:ℝ) * M ≤ R := (le_abs_self _).trans ((norm_fst_le _).trans hpair)
  have hma : m ∈ Icc 0 (fixedEdge s t n w) := by
    unfold m anchor
    split
    · exact ⟨hmfix,le_rfl⟩
    exact ⟨le_rfl,hmfix⟩
  obtain ⟨u,hu,hmin⟩ := hu' m hma
  have hle : m ≤ M := hma.2.trans (sub_le_self _ (margin_mem hn₀).1.le)
  have hnm := (mul_le_mul_of_nonneg_left hle hn'.le).trans hM
  have hm₁ := (le_div_iff₀' hn').mpr hnm
  have hm₂ : r*m ≤ min δ 1 := by
    apply le_trans (mul_le_mul_of_nonneg_left hm₁ hr.le)
    refine le_trans (le_of_eq ?_) hlim'
    unfold r
    rw [← mul_div_assoc,div_eq_div_iff hn'.ne' hr.ne',mul_comm _ R,mul_assoc,
      mul_self_sqrt hn'.le]
  have hv : ‖v‖ ≤ R+1 := by
    have he' : ‖X-v‖ ≤ 1 := he.le.trans (min_le_right _ _)
    rw [norm_sub_rev] at he'
    exact (norm_le_norm_sub_add _ X).trans ((add_le_add he' hX).trans (add_comm _ _).le)
  obtain ⟨z,hza,hzf,hzv⟩ := htrial m ⟨hma.1,hm₁.trans_lt hs'⟩
    (by intro hh; simp [anchor,m,hh]) v (optimum_mem t f Z) hv
  have hzr : ‖r • z‖ ≤ D := by
    apply (norm_le_norm_sub_add _ v).trans
    apply (add_le_add ((hzv.trans hm₂).trans (min_le_right _ _)) hv).trans
    unfold D
    linarith
  have hzp := hpos m hma u hu z (by
    rw [le_div_iff₀' hr,← show ‖r‖ = r by exact norm_of_nonneg hr.le,← norm_smul]
    exact hzr) hza
  have h₁ := htr m ⟨hma.1, hle⟩ hnm
  rw [mul_div_cancel₀ _ hR.ne'] at h₁
  have hR' : R ≤ D := by unfold D; linarith
  have hexp := hs m ⟨hma.1, (le_div_iff₀' hn').mpr (hnm.trans hR')⟩ u hu hmin
  obtain ⟨hxp, hupper, hlower⟩ := hmax u hu
  have h₂ := hexp x (hX.trans hR') (admissible_domain hxa) hxp
  have h₃ := hexp z hzr (admissible_domain hza) hzp
  have h₄ (y : V) (hy : ‖y‖ ≤ D) (hyv : ‖y-v‖ ≤ min δ 1) :
      |cost t Z y - cost t Z v| ≤ η :=
    (hcost Z y _ hZ (hyv.trans (min_le_left _ _))).trans ((mul_le_mul_of_nonneg_left
      (add_le_add_right (pow_le_pow_left₀ (norm_nonneg _) hy 2) 1) (by positivity)).trans
        (div_mul_cancel₀ _ (by positivity)).le)
  have h₅ : |(if active f then n*M else (0:ℝ)) - n*m| ≤ marginCost n := by
    unfold m anchor
    split
    · rw [← mul_sub,show M-fixedEdge s t n w = margin n by unfold fixedEdge M; ring,
        abs_of_nonneg (mul_nonneg hn'.le (margin_mem hn₀).1.le),marginCost]
      apply mul_le_mul_of_nonneg_left _ hn'.le
      nlinarith [mul_nonneg (margin_mem hn₀).1.le (abs_nonneg (log (margin n))),
        (margin_mem hn₀).1]
    simp only [mul_zero,sub_zero,abs_zero,marginCost]
    unfold margin
    positivity
  have h₆ := shifted_base s ht hp hu
  have h₇ : gapGain s t Q n w = realTotal s t n w (Q n w) -
      realTotal s t n w (trueParam 1 t) := by
    rw [gapGain, realTotal, realTotal, ← Finset.sum_sub_distrib]
    refine Finset.sum_congr rfl fun i _ ↦ ?_
    simp [leftGaps, inside, (hp i).1, (hp i).2]
  have hupp : realTotal s t n w (Q n w) ≤ shiftedSum t n u x + marginCost n := hupper
  have hlow := hlower z hza hzf hzp
  have hcx := h₄ X (hX.trans hR') he.le
  have hcz := h₄ (r • z) hzr (hzv.trans hm₂)
  change |shiftedSum t n u x - shiftedSum t n u 0 + cost t Z X| ≤ η at h₂
  change |shiftedSum t n u z - shiftedSum t n u 0 + cost t Z (r • z)| ≤ η at h₃
  rw [hn,h₇]
  change |realTotal s t n w (Q n w) - realTotal s t n w (trueParam 1 t) -
    ((if active f then n*M else (0:ℝ))/2 - cost t Z v)| < ε
  rw [abs_le] at h₁ h₂ h₃ h₅ hcx hcz
  rw [abs_lt]
  change marginCost n ≤ η at hmargin
  have hε' : ε = 6*η := by unfold η; ring
  constructor
  · linarith only [h₁,h₃,hcz,h₅,h₆,hlow,hmargin,hη,hε']
  · linarith only [h₁,h₂,hcx,h₅,h₆,hupp,hmargin,hη,hε']

end Asymptotics.FKMLContact.Vector
