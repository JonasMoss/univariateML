module

public import Asymptotics.Families.GandhScaleSkewEscape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment in the Tukey scale and skew plane

For bounded skew each noncentral observation pays at least three quarters
of the Gaussian tail cost of small scale, up to a constant. The two median
counts then force strict decay. Together with the skew escape estimates
this gives compact superlevel sets inside the admissible domain.

## Deviations

The positive tail and the median are fixed. The result gives a maximizing
pair without assuming uniqueness.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

def coeff (h y : ℝ) : ℝ := if y = 0 then h else -(3/4)

private theorem penalty {G : ℝ} (hh : 0 < h) (hy : y ≠ 0) (hv : |v| ≤ G)
    (hs : 0 < σ) (hz : F h v σ z = y) :
    log |y| ≤ log σ + h * (z^2/2) + (G+1) * |z| ∧
    log |y| ≤ log (J h v σ z) + (2*G+1) * |z| := by
  have ha := abs_pos.mpr hy
  have hj := jpos hh hs v z
  have he : |y| ≤ exp (2*|v| * |z|) * J h v σ z * |z| := by
    simpa only [J, sub_zero] using offset_bound hs hh.le
      (show forward (shape v) 0 σ h z = y from hz)
  have ht : 0 < |z| := pos_of_mul_pos_right (ha.trans_le he) (by positivity)
  have hJ := log_le_log ha he
  rw [log_mul (by positivity) ht.ne', log_mul (exp_pos _).ne' hj.ne', log_exp] at hJ
  have he' : |y| ≤ σ * W h z * (exp (|v| * |z|) * |z|) := by
    rw [← hz]
    change |0 + σ * W h z * (shape v).B z| ≤ _
    rw [zero_add, abs_mul, abs_of_pos (mul_pos hs (wpos h z))]
    exact mul_le_mul_of_nonneg_left (B_bound v z) (mul_pos hs (wpos h z)).le
  have hW := log_le_log ha he'
  rw [log_mul (mul_pos hs (wpos h z)).ne' (by positivity), log_mul hs.ne' (wpos h z).ne',
    log_mul (exp_pos _).ne' ht.ne', log_exp, W, log_exp] at hW
  constructor <;> linarith [log_le_sub_one_of_pos ht, mul_le_mul_of_nonneg_right hv ht.le]

theorem bounded_cell (hh : 0 < h) (G y : ℝ) :
    ∃ A : ℝ, ∀ v σ, |v| ≤ G → 0 < σ →
      h * L h y v σ ≤ A - coeff h y * log σ := by
  by_cases hy : y = 0
  · subst y
    refine ⟨0, fun v σ _ hs ↦ ?_⟩
    simp [center hh hs, coeff]
  let T := h*(2*G+1) + (3/4)*(G+1)
  refine ⟨2*T^2/h - (h+3/4)*log |y|, fun v σ hv hs ↦ ?_⟩
  let z := Z h y v σ
  have hz : F h v σ z = y := evaluate hh hs v y
  obtain ⟨ha, hb⟩ := penalty hh hy hv hs hz
  have ht : T * |z| ≤ 2*T^2/h + h*z^2/8 := by
    have he := sq_nonneg (h*|z| - 4*T)
    rw [sub_sq, mul_pow, sq_abs] at he
    apply (mul_le_mul_iff_right₀ hh).mp
    rw [mul_add, mul_div_cancel₀ _ hh.ne']
    linarith
  rw [log_at hh hs hz, coeff, ite_eq_right hy]
  unfold T at ht
  linarith only [ha, ht, mul_le_mul_of_nonneg_left hb hh.le]

theorem Safe.sum_neg {x : Fin n → ℝ} (hp : Safe h x) (hn : 0 < n) (hh : 0 < h) :
    ∑ i, coeff h (x i) < 0 := by
  obtain ⟨j, hj⟩ := hp.off_center hn hh
  have hc (y : ℝ) (hy : y ≠ 0) : 2 * coeff h y < central h y + central h (-y) := by
    rcases lt_or_gt_of_ne hy with h'|h'
    · simp [coeff, central, h', hy, not_lt.mpr h'.le]
      norm_num
    simp [coeff, central, h', hy, not_lt.mpr h'.le]
    norm_num
  have hlt : ∑ i, 2 * coeff h (x i) < ∑ i, (central h (x i) + central h ((-x) i)) := by
    refine Finset.sum_lt_sum (fun i _ ↦ ?_) ⟨j, Finset.mem_univ _, hc _ hj⟩
    by_cases hi : x i = 0
    · simp [coeff, central, hi]
      linarith
    exact (hc _ hi).le
  rw [← Finset.mul_sum, Finset.sum_add_distrib] at hlt
  linarith [hp.1.median, hp.2.median]

variable {x : Fin n → ℝ}

theorem Safe.skew (hp : Safe h x) (hn : 0 < n) (hh : 0 < h) (b : ℝ) :
    ∃ G : ℝ, ∀ v σ, 0 < σ → b ≤ total h x v σ → |v| ≤ G := by
  obtain ⟨G, hG⟩ := eventually_atTop.1 ((hp.1.escape hn hh b).and (hp.2.escape hn hh b))
  refine ⟨G, fun v σ hs hl ↦ ?_⟩
  by_contra! hg
  obtain ⟨hr, hl'⟩ := hG _ hg.le
  rcases le_total 0 v with hv|hv
  · rw [abs_of_nonneg hv] at hr
    exact (hr σ hs).not_ge hl
  rw [abs_of_nonpos hv] at hl'
  exact (hl' σ hs).not_ge (by rw [total_flip hh hs]; exact hl)

theorem Safe.box (hp : Safe h x) (hn : 0 < n) (hh : 0 < h) (b : ℝ) :
    ∃ G a d : ℝ, 0 < a ∧ ∀ v σ, 0 < σ → b ≤ total h x v σ →
      (v, σ) ∈ Icc (-G) G ×ˢ Icc a d := by
  obtain ⟨G, hG⟩ := hp.skew hn hh b
  choose A hA using fun i ↦ bounded_cell hh G (x i)
  have hc := neg_pos.mpr (hp.sum_neg hn hh)
  let a := exp ((h*b - ∑ i, A i) / -(∑ i, coeff h (x i)))
  let d := exp ((G+1)^2/2 - b/n)
  refine ⟨G, a, d, exp_pos _, fun v σ hs hb ↦ ?_⟩
  have hv := hG v σ hs hb
  refine ⟨abs_le.mp hv, ?_, ?_⟩
  · have hu := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hA i v σ hv hs
    simp only [Finset.sum_sub_distrib, ← Finset.sum_mul, ← Finset.mul_sum] at hu
    apply (Real.le_log_iff_exp_le hs).mp
    rw [div_le_iff₀ hc]
    unfold total at hb
    linarith [mul_le_mul_of_nonneg_left hb hh.le]
  have hn' : (0 : ℝ) < n := by positivity
  have hl (i : Fin n) : L h (x i) v σ ≤ -log σ + (G+1)^2/2 := by
    have hs' := score_scale hs hh.le hs le_rfl v (Z h (x i) v σ)
    have hG' : (|v|+1)^2 ≤ (G+1)^2 := by gcongr
    unfold L
    linarith [abs_nonneg (Z h (x i) v σ)]
  have hu := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ hl i
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hu
  apply (Real.log_le_iff_le_exp hs).mp
  rw [le_sub_comm, div_le_iff₀ hn']
  unfold total at hb
  linarith

theorem continuous_total (x : Fin n → ℝ) (hh : 0 < h) :
    ContinuousOn (fun p : ℝ × ℝ ↦ total h x p.1 p.2) {p | 0 < p.2} := by
  apply continuousOn_finsetSum
  intro i _
  have hf : ContinuousOn (fun p : ℝ × ℝ ↦ GandhSkew.f (x i) (((0, p.2), h), p.1))
      {p | 0 < p.2} :=
    GandhSkew.joint.comp (f := fun p : ℝ × ℝ ↦ (x i, (((0, p.2), h), p.1)))
      (by fun_prop) (fun p hp ↦ ⟨trivial, hp, hh.le⟩)
  have he (p : ℝ × ℝ) (hp : 0 < p.2) :
      GandhSkew.f (x i) (((0, p.2), h), p.1) = exp (L h (x i) p.1 p.2) := by
    rw [log_density hh hp, sub_zero]
  apply (hf.log (fun p hp ↦ by rw [he p hp]; exact (exp_pos _).ne')).congr
  intro p hp
  dsimp only
  rw [he p hp, log_exp]

def Best (h : ℝ) (x : Fin n → ℝ) :=
  ∃ v σ : ℝ, 0 < σ ∧ ∀ w t, 0 < t → total h x w t ≤ total h x v σ

theorem Safe.best (hp : Safe h x) (hn : 0 < n) (hh : 0 < h) : Best h x := by
  obtain ⟨G, a, d, ha, hK⟩ := hp.box hn hh (total h x 0 1)
  let K := Icc (-G) G ×ˢ Icc a d
  have hk : IsCompact K := isCompact_Icc.prod isCompact_Icc
  have hs : K ⊆ {p | 0 < p.2} := fun p h ↦ ha.trans_le h.2.1
  have ht := hK 0 1 one_pos le_rfl
  obtain ⟨p, hp', hm⟩ := hk.exists_isMaxOn ⟨_, ht⟩ ((continuous_total x hh).mono hs)
  have hm' (w t : ℝ) (hh' : (w, t) ∈ K) :
      total h x w t ≤ total h x p.1 p.2 := @hm (w, t) hh'
  refine ⟨p.1, p.2, hs hp', fun w t hs' ↦ ?_⟩
  rcases le_total (total h x w t) (total h x 0 1) with h'|h'
  · exact h'.trans (hm' 0 1 ht)
  exact hm' w t (hK w t hs' h')

end
end Asymptotics.GandhScaleSkew
end
