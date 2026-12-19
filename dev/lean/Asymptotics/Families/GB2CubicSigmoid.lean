module

public import Asymptotics.Families.LeftGB2ModeJets

set_option linter.style.header false

/-! # Identifying a sigmoid approaching a step

A sigmoid is log concave, as is its complement. Three equally spaced
observations of its affine rescaling therefore pin down a plateau when
the first two values coalesce and the third stays distinct. Applying the
argument on both sides recovers the two levels. The transition must then
shrink to the jump.

## Deviations

Only values off the jump are prescribed. The result is deterministic
and does not require bounded parameters.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Cubic
noncomputable section

private theorem sigmoid_mid {x y z : ℝ} (h : x + z = 2 * y) :
    sigmoid x * sigmoid z ≤ sigmoid y ^ 2 := by
  simp only [sigmoid_def]
  rw [← mul_inv, inv_pow]
  apply (inv_le_inv₀ (by positivity) (by positivity)).mpr
  have he : exp (-x) * exp (-z) = exp (-y)^2 := by
    rw [← exp_add, pow_two, ← exp_add, show -x + -z = -y + -y by linarith]
  have hd : 2 * exp (-y) ≤ exp (-x) + exp (-z) := by
    apply le_of_sq_le_sq _ (by positivity)
    nlinarith only [sq_nonneg (exp (-x)-exp (-z)),he]
  linarith only [he,hd]

private theorem plateau {L x y z : ℕ → ℝ} {a b : ℝ} (hab : a < b)
    (hx : Tendsto x atTop (𝓝 a)) (hy : Tendsto y atTop (𝓝 a))
    (hz : Tendsto z atTop (𝓝 b)) (hpos : ∀ i, 0 ≤ L i + x i)
    (h : ∀ i, (L i + x i) * (L i + z i) ≤ (L i + y i) ^ 2) :
    Tendsto L atTop (𝓝 (-a)) := by
  have ht := (hz.add hx).sub (hy.const_mul 2)
  have hp : 0 < b+a-2*a := by linarith
  have hu := ((hy.sub hx).pow 2).div ht hp.ne'
  have hl : Tendsto (fun i ↦ L i + x i) atTop (𝓝 0) := by
    simp only [sub_self,zero_pow (by decide : 2 ≠ 0),zero_div] at hu
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hu
      (.of_forall hpos) ?_
    filter_upwards [ht.eventually (lt_mem_nhds hp)] with i hi
    rw [Pi.div_apply,le_div_iff₀ hi]
    linarith only [h i]
  simpa using hl.sub hx

def transition (m t L R y : ℝ) := (L+R)*sigmoid ((y-m)/t) - L

private theorem level {m t L R : ℕ → ℝ} {A B : ℝ}
    (h : 0 < A + B) (hs : ∀ i, 0 < L i + R i)
    (hl : ∀ y : ℝ, y < 0 →
      Tendsto (fun i ↦ transition (m i) (t i) (L i) (R i) y) atTop (𝓝 (-A)))
    (hr : ∀ y : ℝ, 0 < y →
      Tendsto (fun i ↦ transition (m i) (t i) (L i) (R i) y) atTop (𝓝 B)) :
    Tendsto L atTop (𝓝 A) := by
  have hh : -A < B := by linarith
  have ha := plateau (L := L) hh (hl (-3) (by norm_num)) (hl (-1) (by norm_num))
    (hr 1 one_pos)
  rw [← neg_neg A]
  apply ha
  · intro i
    simp only [transition,add_sub_cancel]
    exact (mul_pos (hs i) (sigmoid_pos _)).le
  · intro i
    simp only [transition,add_sub_cancel]
    rw [mul_pow,mul_mul_mul_comm,← sq]
    apply mul_le_mul_of_nonneg_left _ (sq_nonneg _)
    apply sigmoid_mid
    ring

theorem transition_limit {m t L R : ℕ → ℝ} {A B : ℝ}
    (h : 0 < A + B) (hs : ∀ i, 0 < L i + R i) (ht : ∀ i, 0 < t i)
    (hl : ∀ y : ℝ, y < 0 →
      Tendsto (fun i ↦ transition (m i) (t i) (L i) (R i) y) atTop (𝓝 (-A)))
    (hr : ∀ y : ℝ, 0 < y →
      Tendsto (fun i ↦ transition (m i) (t i) (L i) (R i) y) atTop (𝓝 B)) :
    Tendsto L atTop (𝓝 A) ∧ Tendsto R atTop (𝓝 B) ∧
    Tendsto m atTop (𝓝 0) ∧ Tendsto t atTop (𝓝 0) := by
  have hL := level h hs hl hr
  have symm (i : ℕ) (y : ℝ) : transition (-m i) (t i) (R i) (L i) y =
      -transition (m i) (t i) (L i) (R i) (-y) := by
    unfold transition
    rw [show (-y-m i)/t i = -((y - -m i)/t i) by ring,sigmoid_neg]
    ring
  have hR : Tendsto R atTop (𝓝 B) := by
    apply level (m := fun i ↦ -m i) (t := t) (R := L) (B := A) (by linarith)
      (fun i ↦ by rw [add_comm]; exact hs i)
    · intro y hy
      simpa only [symm] using (hr (-y) (by linarith)).neg
    · intro y hy
      simpa only [symm,neg_neg] using (hl (-y) (by linarith)).neg
  have he (i : ℕ) (y : ℝ) :
      (transition (m i) (t i) (L i) (R i) y + L i) / (L i + R i) =
        sigmoid ((y-m i)/t i) := by
    rw [transition,sub_add_cancel,mul_div_cancel_left₀ _ (hs i).ne']
  have hn (y : ℝ) (hy : y < 0) :
      Tendsto (fun i ↦ sigmoid ((y-m i)/t i)) atTop (𝓝 0) := by
    simpa only [Pi.div_def,he, neg_add_cancel, zero_div] using
      ((hl y hy).add hL).div (hL.add hR) h.ne'
  have hp (y : ℝ) (hy : 0 < y) :
      Tendsto (fun i ↦ sigmoid ((y-m i)/t i)) atTop (𝓝 1) := by
    simpa only [Pi.div_def,he,show (B+A)/(A+B) = 1 by rw [add_comm B,div_self h.ne']] using
      ((hr y hy).add hL).div (hL.add hR) h.ne'
  refine ⟨hL,hR,tendsto_order.mpr ⟨?_,?_⟩,tendsto_order.mpr ⟨?_,?_⟩⟩
  · intro y hy
    filter_upwards [(hn y hy).eventually (gt_mem_nhds (sigmoid_pos 0))] with i hi
    linarith only [(div_lt_iff₀ (ht i)).mp (sigmoid_lt_iff.mp hi)]
  · intro y hy
    filter_upwards [(hp y hy).eventually (lt_mem_nhds (sigmoid_lt_one 0))] with i hi
    linarith only [(lt_div_iff₀ (ht i)).mp (sigmoid_lt_iff.mp hi)]
  · exact fun y hy ↦ .of_forall fun i ↦ hy.trans (ht i)
  · intro y hy
    filter_upwards [(hn (-y) (by linarith)).eventually (gt_mem_nhds (sigmoid_pos (-1))),
      (hp y hy).eventually (lt_mem_nhds (sigmoid_lt_one 1))] with i hi hj
    linarith only [(div_lt_iff₀ (ht i)).mp (sigmoid_lt_iff.mp hi),
      (lt_div_iff₀ (ht i)).mp (sigmoid_lt_iff.mp hj)]

end
end Asymptotics.GB2Cubic
end
