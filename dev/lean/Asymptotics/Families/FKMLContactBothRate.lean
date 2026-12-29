module

public import Asymptotics.Families.FKMLContactBothCompare
import all Asymptotics.Families.FKMLContactSpanRate
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite bothShift rates before estimating the regular shape, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2:ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

theorem both_critical_tight (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) :
    BoundedInProbability P (fun n w ↦ criticalRate n * bothShift c (Q n w)) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have htight := boundedInProbability_of_limit ((reference_joint s).continuous_comp continuous_snd)
  obtain ⟨D,hD,hc⟩ := both_compare s ht hm h hfast hslow hfree (Z:=reference (rightGaps s 1 c)) htight
    (show (1:ℝ)/4 ∈ Ioc (0:ℝ) (1/4) from ⟨by norm_num,le_rfl⟩)
  obtain ⟨B,hB,hfit⟩ := both_fit s ht hm h hfast hslow hfree
  apply tight_comparison (X:=reference (rightGaps s 1 c)) htight
  intro R hR
  let δ := 16*(1+R+D*(B+B))
  have hd : 0 < δ := by unfold δ; positivity
  have hh := hc δ hd (δ/4) (by positivity) R hR (D*(B+B)) (by positivity)
    (by unfold δ; nlinarith)
  refine ⟨2*δ+R,by positivity,?_⟩
  filter_upwards [hh,free_critical s hd,free_critical_zero s,hfit] with i hi hroot hz hf hr
  simp only [profileRate,↓reduceIte] at hi
  have hD' := mul_le_mul_of_nonneg_left (add_le_add hf.2.2.1 hf.2.1) (show 0 ≤ D*(i.1:ℝ) by positivity)
  rw [← add_mul,show D*(i.1:ℝ)*((B+B)*logWindow i.1) = D*(B+B)*criticalRate i.1 by
    rw [← critical_window_eq]; ring] at hD'
  rw [hz] at hi
  rw [norm_eq_abs] at hr ⊢
  have hclose := hi hr hD' hroot.1 hroot.2
  linarith only [abs_sub_abs_le_abs_sub (criticalRate i.1*bothShift c (Q i.1 i.2)) (reference (rightGaps s 1 c) i.1 i.2),hclose,hr]

theorem both_fractional_close (ht : t ∈ Ioo (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) (hfast : f.fast = true) (hslow : f.slow = true)
    (hfree : f.loc = true ∨ f.scale = true) :
    Tendsto (fun i ↦ (i.1:ℝ)^t*bothShift t (Q i.1 i.2)-empiricalRoot s t i.1 i.2)
      (highProbability P) (𝓝 0) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have htight := boundedInProbability_of_limit ((empirical_joint s ht).continuous_comp continuous_snd)
  obtain ⟨B,hB,hfit⟩ := both_fit s ht' hm h hfast hslow hfree
  rw [Metric.tendsto_nhds]
  intro ε hε
  apply highProbability_of_bounded (empirical_tight s ht)
  intro R hR
  obtain ⟨b,hb,hroot⟩ := empirical_drift s ht (half_pos hε) hR
  apply highProbability_of_bounded (raw_tight s ht')
  intro M hM
  let k := min (1/4) (b/16/(1+M))
  have hk : k ∈ Ioc (0:ℝ) (1/4) := ⟨by unfold k; positivity,min_le_left _ _⟩
  obtain ⟨D,hD,hc⟩ := both_compare s ht' hm h hfast hslow hfree (Z:=empiricalRoot s t) htight hk
  have hsmall : k*(1+M) ≤ b/16 := (le_div_iff₀ (by positivity : 0 < 1+M)).mp (min_le_right _ _)
  have hh := hc _ (half_pos hε) b hb M hM (b/8) (by positivity) (by linarith)
  have hs := (faster ht).const_mul (D*(B+B))
  rw [mul_zero] at hs
  filter_upwards [hh,hfit,hroot,highProbability_atTop P (hs.eventually (ge_mem_nhds
    (by positivity : 0 < b/8))),highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hf hz hs' hn hm' hr
  simp only [profileRate,ite_eq_right ht.1.ne',norm_eq_abs] at hi hm'
  rw [← mul_div_assoc,div_le_iff₀ (by positivity : 0 < (i.1:ℝ)^t),← critical_window_eq] at hs'
  have hD' := mul_le_mul_of_nonneg_left (add_le_add hf.2.2.1 hf.2.1) (show 0 ≤ D*(i.1:ℝ) by positivity)
  rw [← add_mul] at hD'
  have ha := hi hm' (hD'.trans (by linarith only [hs'])) hz.1
    (hz.2 ((le_abs_self _).trans hr))
  rwa [Real.dist_eq,sub_zero,← show 2*(ε/2) = ε by ring]

end Asymptotics.FKMLContact
