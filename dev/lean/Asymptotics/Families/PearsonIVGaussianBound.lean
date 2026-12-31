module

public import Asymptotics.Families.PearsonIVGaussianPaths
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bounding the Pearson IV power above a Gaussian comparison

Any sequence of fits with power diverging and likelihood bounded
below has bounded modes and widths. A positive width limit gives
the Gaussian comparison. If the width vanishes, a single off-center
observation combined with an arbitrarily strong tail exponent
prevents a fit from staying competitive.

## Deviations

The comparison is strict for this bound. A finite candidate tying
a limiting score is handled in the attainment theorems.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {ι : Type*} {l : Filter ι} {P : ι → V} {p : V} {w u c : ℝ}
variable {n : ℕ} {x : Fin n → ℝ} {B : ℝ}

theorem level_bound (hn : 0 < n) (hp : p ∈ proper) (hb : B ≤ value x p) :
    width p ≤ exp (1 - B/n) ∧ |mode p| ≤ ‖x‖ + exp (-(B/n)) := by
  have hne : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  obtain ⟨i, _, hmax⟩ := Finset.exists_max_image Finset.univ (fun j ↦ L (x j) p)
    Finset.univ_nonempty
  have hle : B / n ≤ L (x i) p := by
    rw [div_le_iff₀' (by positivity)]
    refine hb.trans ?_
    simpa only [value, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] using
      (Finset.sum_le_sum hmax)
  constructor
  · rw [← log_le_iff_le_exp (width_pos hp)]
    linarith [height hp, peak hp (x i)]
  have hd : |x i - mode p| ≤ exp (-(B/n)) := by
    by_cases h : x i = mode p
    · rw [h, sub_self, abs_zero]
      exact (exp_pos _).le
    rw [← log_le_iff_le_exp (abs_pos.mpr (sub_ne_zero.mpr h))]
    linarith [distance hp h]
  have ht : |x i| ≤ ‖x‖ := by rw [← Real.norm_eq_abs]; exact norm_le_pi_norm x i
  convert (abs_add_le (x i) (-(x i - mode p))).trans (add_le_add ht
    ((abs_neg _).trans_le hd)) using 2
  ring

theorem loss (hp : p ∈ proper) (x : Fin n → ℝ) (i : Fin n) :
    value x p ≤ (n:ℝ)*H p - (H p - L (x i) p) := by
  have hh := Finset.single_le_sum (f := fun j ↦ H p - L (x j) p)
    (fun j _ ↦ sub_nonneg.mpr (peak hp _)) (Finset.mem_univ i)
  rw [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at hh
  unfold value
  linarith

theorem width_nonzero [l.NeBot] [l.IsCountablyGenerated] (hp : ∀ᶠ i in l, P i ∈ proper)
    (hm : Tendsto (fun i ↦ P i 2) l atTop) (hc : Tendsto (fun i ↦ mode (P i)) l (𝓝 c))
    (hw : Tendsto (fun i ↦ width (P i)) l (𝓝 w))
    (hb : ∀ᶠ i in l, B ≤ value x (P i)) {j : Fin n} (hj : x j ≠ c) : 0 < w := by
  have hw' := ge_of_tendsto hw (hp.mono fun _ hi ↦ (width_pos hi).le)
  rcases hw'.eq_or_lt with rfl|h
  · have hz : Tendsto (fun i ↦ width (P i)) l (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hw,hp.mono fun _ hi ↦ width_pos hi⟩
    let r : ℝ := n+1
    let a : ℝ := 1 / (2*r)
    let b := |x j - c|/2
    have hr : 0 < r := by unfold r; positivity
    have ha : 0 < a := by unfold a; positivity
    have hd := abs_pos.mpr (sub_ne_zero.mpr hj)
    have hb' : 0 < b := half_pos hd
    have hg := ((hc.const_sub (x j)).abs).eventually
      (eventually_gt_nhds (show b < |x j - c| from half_lt_self hd))
    have ht := ((tendsto_const_nhds (x := (1:ℝ))).div_atTop (root_limit hm)).eventually
      (eventually_lt_nhds ha)
    let K := r*(1-log a) - r*log b - B
    have hg' := (height_limit hp hm).eventually
      (eventually_gt_nhds (sub_one_lt _))
    have hlog := (tendsto_log_nhdsGT_zero.comp hz).eventually
      (eventually_lt_atBot (-log (sqrt (2*π)) - 1 - K))
    obtain ⟨i,hi,hb₁,hb₂,hb₃,hb₄,hb₅⟩ :=
      (hp.and (hb.and (hg.and (ht.and (hg'.and hlog))))).exists
    have hh : 0 < P i 2 := by linarith [hi.2]
    have hh' : r * (a + 1/sqrt (2*P i 2))^2 ≤ 1 := by
      calc
        _ ≤ r * (a + a)^2 := by gcongr
        _ = 1/r := by unfold a; field_simp; norm_num
        _ ≤ 1 := by rw [div_le_iff₀ hr]; unfold r; linarith
    have hd' : x j ≠ mode (P i) := sub_ne_zero.mp (abs_pos.mp (hb'.trans hb₂))
    have hu := tail hi hd' hr ha hh'
    have hll := mul_le_mul_of_nonneg_left (log_le_log hb' hb₂.le) hr.le
    dsimp only [Function.comp_apply,K,r] at hb₅ hll hu
    linarith [loss hi x j]
  exact h

/-- A condition on possible limiting modes. For all but one of the
free-power masks the allowed set C is the real line. -/
def Centers (S : Set V) (C : Set ℝ) : Prop :=
  ∀ (P : ℕ → V), (∀ i, P i ∈ S) → Tendsto (fun i ↦ P i 2) atTop atTop →
    ∀ c w, Tendsto (fun i ↦ mode (P i)) atTop (𝓝 c) →
      Tendsto (fun i ↦ width (P i)) atTop (𝓝 w) → c ∈ C

theorem bounded (hn : 0 < n) {S : Set V} {C : Set ℝ} (hs : S ⊆ proper)
    (hc : Centers S C) (h : ∀ c ∈ C, ∀ w > 0, normal x c w < B) :
    ∃ M, ∀ p ∈ S, B ≤ value x p → p 2 ≤ M := by
  by_contra! hbad
  choose P hp hb hm using fun i : ℕ ↦ hbad (i:ℝ)
  have hu : Tendsto (fun i ↦ P i 2) atTop atTop :=
    tendsto_atTop_mono (fun i ↦ (hm i).le) tendsto_natCast_atTop_atTop
  let K := max (‖x‖ + exp (-(B/n))) (exp (1-B/n))
  have hk (i : ℕ) : (mode (P i), width (P i)) ∈ Metric.closedBall (0:ℝ × ℝ) K := by
    rw [Metric.mem_closedBall,dist_zero_right,Prod.norm_def,Real.norm_eq_abs,
      Real.norm_eq_abs,abs_of_pos (width_pos (hs (hp i)))]
    have hh := level_bound hn (hs (hp i)) (hb i)
    exact max_le_max hh.2 hh.1
  obtain ⟨q,_,g,hg,hq⟩ := (isCompact_closedBall (0:ℝ × ℝ) K).tendsto_subseq hk
  have ht := hu.comp hg.tendsto_atTop
  have ha := hc (P ∘ g) (fun i ↦ hp _) ht q.1 q.2 hq.fst_nhds hq.snd_nhds
  obtain ⟨j,hj⟩ := not_constant hn (fun w hw ↦ (h _ ha w hw).le)
  have hp' : ∀ᶠ i in atTop, (P ∘ g) i ∈ proper := .of_forall fun _ ↦ hs (hp _)
  have hb' : ∀ᶠ i in atTop, B ≤ value x ((P ∘ g) i) := .of_forall fun _ ↦ hb _
  have hw := width_nonzero hp' ht hq.fst_nhds hq.snd_nhds hb' hj
  exact (h _ ha _ hw).not_ge (ge_of_tendsto (normal_limit hp' ht hq.fst_nhds hq.snd_nhds hw x) hb')

theorem centers_univ (S : Set V) : Centers S univ := fun _ _ _ _ _ _ _ ↦ mem_univ _

theorem held_centers {S : Set V} {t ν : ℝ} (hs : S ⊆ proper)
    (hh : ∀ p ∈ S, p 0 = t ∧ p 3 = ν) : Centers S {t} := by
  intro P hp hm c w hc hw
  have hlim := (hw.div_atTop (root_limit hm)).mul_const |ν|
  rw [zero_mul] at hlim
  have hz : Tendsto (fun i ↦ mode (P i)) atTop (𝓝 t) := by
    apply tendsto_iff_dist_tendsto_zero.mpr
    refine squeeze_zero (fun _ ↦ dist_nonneg) (fun i ↦ ?_) hlim
    have ha := hs (hp i)
    have h := ha.1
    have h₁ : 0 < 2 * P i 2 := by linarith [ha.2]
    have hr := sqrt_pos.mpr h₁
    obtain ⟨ht,hν⟩ := hh _ (hp i)
    rw [Real.dist_eq,mode,ht,hν,sub_right_comm,sub_self,zero_sub,abs_neg,abs_div,abs_mul,
      abs_of_pos h,abs_of_pos h₁,mul_div_right_comm]
    apply mul_le_mul_of_nonneg_right _ (abs_nonneg _)
    have hlt : P i 1 ≤ sqrt (2 * P i 2) * width (P i) := by
      apply le_of_sq_le_sq _ (mul_nonneg hr.le (width_pos ha).le)
      rw [mul_pow,sq_sqrt h₁.le,width_sq ha,Q_eq ha,mul_div_cancel₀ _ h₁.ne']
      exact le_add_of_nonneg_left (sq_nonneg _)
    rw [div_le_div_iff₀ h₁ hr]
    convert mul_le_mul_of_nonneg_right hlt hr.le using 1
    rw [mul_right_comm, ← sq, sq_sqrt h₁.le,mul_comm]
  exact tendsto_nhds_unique hc hz

end Power

end
end Asymptotics.PearsonIV.Mixed
end
