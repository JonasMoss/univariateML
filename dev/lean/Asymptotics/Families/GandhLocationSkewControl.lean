module

public import Asymptotics.Families.GandhLocationSkewFit
public import Asymptotics.Families.GandhSkewWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Strong consistency for estimating Tukey median and skew

Outside a small window about any median, the log density loses
at least a positive multiple of log |g|. The window contains a uniformly
small empirical fraction. A second application with the tail event
controls large medians at bounded skew. Compact separation then applies.

## Deviations

The scale and strictly positive tail are held at truth. The conclusion
concerns global likelihood fits.
-/

@[expose] public section

open Set Real Filter Topology UnivariateML GQuantile
open Asymptotics.GandhScaleSkew Asymptotics.GandhSkew
open MeasureTheory ProbabilityTheory

namespace Asymptotics.GandhLocationSkew

noncomputable section

variable {n : ℕ} {x : Fin n → ℝ} {σ h v m t y z d : ℝ}

variable {p q : P4} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem baseline (hp : p ∈ domain) (s : IIDSample P (ν p)) :
    ∃ B : ℝ, ∀ᵐ ω ∂P, ∀ᶠ (n : ℕ) in atTop,
      exp (n*B) < likelihood n (StrongCriterion.data s n ω) p := by
  obtain ⟨B,hB⟩ := exists_lt (∫ x, log (f x p) ∂ν p)
  have hm : Measurable fun x ↦ log (f x p) :=
    (Asymptotics.GandhTail.cont_x (p := p.1) hp p.2).measurable.log
  refine ⟨B,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae hm
    (Asymptotics.GandhTail.entropy (p := p.1) hp p.2),ordinary hp s] with ω hω ho
  filter_upwards [hω.eventually (lt_mem_nhds hB),eventually_gt_atTop 0] with n hn hn'
  have hi : ∀ i : Fin n, 0 < f (StrongCriterion.data s n ω i) p := fun i ↦ (ho i).1
  rw [← lt_log_iff_exp_lt (prod_pos hi),likelihood,Real.log_prod (fun i _ ↦ (hi i).ne')]
  simp only [empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range] at hn
  rw [← div_eq_inv_mul,lt_div_iff₀ (by positivity),mul_comm B] at hn
  exact hn

theorem estimate {s : IIDSample P (ν p)} {ω : Ω} {a H T : ℝ} {E : Set ℝ}
    (hn : 0 < n) (ht : 0 ≤ T) (ha : empiricalMean s (mark E) n ω < a)
    (hu : ∀ y, L h (y - m) v σ ≤ H + T)
    (he : ∀ y, y ∉ E → L h (y - m) v σ ≤ H) :
    fit h σ (StrongCriterion.data s n ω) m v ≤ n*(H+T*a) := by
  have hi (i : Fin n) : L h (s.obs i ω - m) v σ ≤ H + T*mark E (s.obs i ω) := by
    by_cases hx : s.obs i ω ∈ E
    · simpa [mark,hx] using hu (s.obs i ω)
    simpa [mark,hx] using he _ hx
  have hf := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hi i
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum] at hf
  simp only [empiricalMean,smul_eq_mul,← Fin.sum_univ_eq_sum_range] at ha
  rw [← div_eq_inv_mul,div_lt_iff₀ (by positivity)] at ha
  apply hf.trans
  linarith only [mul_le_mul_of_nonneg_left ha.le ht]

def rate (h : ℝ) := min 1 (1/h)

theorem rate_pos (hh : 0 < h) : 0 < rate h := lt_min one_pos (by positivity)

theorem off (hh : 0 < h) (hs : 0 < σ) (hd : 0 < d) (B : ℝ) :
    ∀ᶠ v : ℝ in atTop, ∀ y, L h y v σ ≤ B - rate h / 2 * log v + 3*log v ∧
      (d ≤ |y| → L h y v σ ≤ B - rate h / 2 * log v) := by
  have hr := rate_pos hh
  have hu : rate h ≤ 1 := min_le_left _ _
  have ht := tendsto_log_atTop.eventually
    (eventually_ge_atTop ((loss h σ d - B)/(rate h / 2)))
  filter_upwards [ht,eventually_ge_atTop 1,left hh hs hd,peak hh hs (-B)] with v hv hv' hl hp y
  have hg := log_nonneg hv'
  have h₁ := mul_le_mul_of_nonneg_right hu hg
  have h₂ := (div_le_iff₀ (half_pos hr)).mp hv
  refine ⟨by linarith [hp y],?_⟩
  intro he
  rcases le_total 0 y with hy|hy
  · rw [abs_of_nonneg hy] at he
    linarith [right hh hs (zero_lt_one.trans_le hv') hd he]
  rw [abs_of_nonpos hy] at he
  have h₃ : rate h * log v ≤ log v/h := by
    simpa only [one_div,div_eq_inv_mul,mul_one] using
      mul_le_mul_of_nonneg_right (show rate h ≤ 1/h from min_le_right _ _) hg
  linarith [hl y (by linarith)]

theorem large_skew (hp : p ∈ domain) (s : IIDSample P (ν p)) (hh : 0 < h) (hs : 0 < σ) (B : ℝ) :
    ∃ V : ℝ, 1 ≤ V ∧ ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ m v, V ≤ |v| →
      fit h σ (StrongCriterion.data s n ω) m v ≤ n*B := by
  obtain ⟨d,hd,ha⟩ := windows hp s (show 0 < rate h/6 from div_pos (rate_pos hh) (by norm_num))
  obtain ⟨V,hV⟩ := eventually_atTop.mp ((off hh hs hd B).and (eventually_ge_atTop 1))
  refine ⟨V,(hV _ le_rfl).2,?_⟩
  filter_upwards [ha] with ω hw
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' m v hv
  obtain ⟨E,he,hE⟩ := hn m
  have ht := log_nonneg (hV _ hv).2
  have hb (y : ℝ) : L h y v σ ≤ B - rate h / 2 * log |v| + 3*log |v| ∧
      (d ≤ |y| → L h y v σ ≤ B - rate h / 2 * log |v|) := by
    rcases le_total 0 v with hu|hu
    · simpa only [abs_of_nonneg hu] using (hV _ hv).1 y
    · have hh' := (hV _ hv).1 (-y)
      rw [abs_of_nonpos hu,flip hh hs,abs_neg] at hh'
      rwa [abs_of_nonpos hu]
  refine (estimate (m := m) hn' (show 0 ≤ 3*log |v| by positivity) he
    (fun y ↦ (hb (y-m)).1) (fun y h ↦ (hb (y-m)).2 (hE _ h))).trans_eq ?_
  ring

theorem large_median (hp : p ∈ domain) (s : IIDSample P (ν p)) (hh : 0 < h) (hs : 0 < σ)
    (B V : ℝ) :
    ∃ M : ℝ, ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ m v, M ≤ |m| → |v| ≤ V →
      fit h σ (StrongCriterion.data s n ω) m v ≤ n*B := by
  let T := 2*|-log σ + (V+1)^2/2 - B|
  obtain ⟨D,_,hd⟩ := remote hh hs (B - T/2) V
  obtain ⟨r,_,hr⟩ := tails hp s (half_pos one_pos)
  refine ⟨D+r,?_⟩
  filter_upwards [hr] with ω hw
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' m v hm hv
  have hu (y : ℝ) : L h (y-m) v σ ≤ B - T/2 + T := by
    have hf : (|v|+1)^2 ≤ (V+1)^2 := by gcongr
    unfold L T
    linarith only [hf,le_abs_self (-log σ + (V+1)^2/2 - B),
      UnivariateML.GandhTail.score_scale hs hh.le hs le_rfl v (Z h (y-m) v σ),
      abs_nonneg (Z h (y-m) v σ)]
  have he (y : ℝ) (hy : y ∉ tailsAt r) : L h (y-m) v σ ≤ B - T/2 := by
    refine (hd (y-m) v ?_ hv).le
    have hy' : |y| ≤ r := not_lt.mp hy
    linarith only [hm,hy',abs_sub_abs_le_abs_sub m y,abs_sub_comm m y]
  refine (estimate hn' (show 0 ≤ T by unfold T; positivity) hn hu he).trans_eq ?_
  ring

end
end Asymptotics.GandhLocationSkew
end
