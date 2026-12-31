module

public import Asymptotics.Families.FKMLUniformSandwich
import Mathlib.Analysis.SpecialFunctions.Log.NegMulLog
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pinning down both fitted radii

Deterministic sequential bounds for the free-scale, one-shape problem.
The trial has clearance ε/n on the free side for any fixed ε > 0.

## Deviations
This module takes the converging empirical errors, consistency and
likelihood comparisons as inputs. The sampling theorem supplies them.
-/

public section
open Real Filter Topology
namespace Asymptotics.FKMLGlobal.Uniform

variable {N r M s L G D : ℕ → ℝ} {E : ℕ → ℝ → ℝ} {S A B : ℝ}

private theorem unscale (hn : Tendsto N atTop atTop)
    (h : Tendsto (fun j ↦ N j * (S - r j)) atTop (𝓝 B)) : Tendsto r atTop (𝓝 S) := by
  have hh := (tendsto_const_nhds (x := S)).sub (h.div_atTop hn)
  rw [sub_zero] at hh
  refine hh.congr' ?_
  filter_upwards [hn.eventually (eventually_gt_atTop 0)] with j hj
  rw [mul_div_cancel_left₀ _ hj.ne',sub_sub_cancel]

private theorem pert {x z : ℕ → ℝ} (hS : 0 < S) (hx : Tendsto x atTop (𝓝 S))
    (hz : Tendsto z atTop (𝓝 S)) :
    Tendsto (fun j ↦ perturb S (x j) (z j)) atTop (𝓝 0) := by
  simpa [perturb] using! (((hz.sub_const S).abs.add (hx.sub_const S).abs).div
    (hz.add hx) (by positivity))

private theorem trial_limit (hS : 0 < S) (hn : Tendsto N atTop atTop)
    (hA : Tendsto (fun j ↦ N j * (S - M j)) atTop (𝓝 A))
    (hB : Tendsto (fun j ↦ N j * (S - r j)) atTop (𝓝 B))
    (hm : ∀ᶠ j in atTop, r j ≤ M j)
    (hD : Tendsto D atTop (𝓝 1))
    (hE : ∀ d : ℕ → ℝ, Tendsto d atTop (𝓝 0) → (∀ᶠ j in atTop, 0 ≤ d j) →
      Tendsto (fun j ↦ E j (d j)) atTop (𝓝 0))
    (hl : ∀ᶠ j in atTop, ∀ l c : ℝ, r j ≤ l → 0 < c → M j + c * (l + r j) ≤ l →
      N j * (S - r j) / S - exp (penalty (r j) l c) / (2 * r j) * (N j * (l - r j)) *
        (D j + E j (widen S (r j) l c)) ≤ G j) :
    ∀ t < (A + B) / (2 * S), ∀ᶠ j in atTop, t < G j := by
  intro t ht
  obtain ⟨ε,hε,hε'⟩ := exists_between (sub_pos.mpr ((lt_div_iff₀ (by positivity)).mp ht))
  let l := fun j ↦ M j + ε / N j
  let c := fun j ↦ (ε / N j) / (l j + r j)
  have hr := unscale hn hB
  have hM := unscale hn hA
  have he := (tendsto_const_nhds (x := ε)).div_atTop hn
  have hL : Tendsto l atTop (𝓝 S) := by simpa only [add_zero] using hM.add he
  have hn0 := hn.eventually (eventually_gt_atTop 0)
  have hp : ∀ᶠ j in atTop, 0 < N j ∧ 0 < r j ∧ r j ≤ l j ∧ 0 < l j ∧ 0 < c j := by
    filter_upwards [hn0,hr.eventually (lt_mem_nhds hS),hm] with j hj hjr hjm
    have hle : r j ≤ l j := hjm.trans (le_add_of_nonneg_right (by positivity))
    have hjl := hjr.trans_le hle
    exact ⟨hj,hjr,hle,hjl,div_pos (by positivity) (by positivity)⟩
  have ha : Tendsto (fun j ↦ N j * (S - l j)) atTop (𝓝 (A - ε)) := by
    refine (hA.sub_const ε).congr' ?_
    filter_upwards [hn0] with j hj
    unfold l
    field_simp
    ring
  have hgap : Tendsto (fun j ↦ N j * (l j - r j)) atTop (𝓝 (B - (A - ε))) :=
    (hB.sub ha).congr fun j ↦ by ring
  have hc : Tendsto c atTop (𝓝 0) := by
    simpa only [zero_div] using! he.div (hL.add hr) (by positivity)
  have hh : Tendsto (fun j ↦ perturb S (r j) (l j) / c j) atTop
      (𝓝 ((|A - ε|+|B|) / ε)) := by
    refine ((ha.abs.add hB.abs).div_const ε).congr' ?_
    filter_upwards [hp] with j hj
    obtain ⟨hj,hjr,_,hjl,_⟩ := hj
    unfold perturb c
    rw [abs_mul,abs_mul,abs_of_pos hj,abs_sub_comm S,abs_sub_comm S]
    field_simp
  have hw : Tendsto (fun j ↦ widen S (r j) (l j) (c j)) atTop (𝓝 0) := by
    simpa only [zero_mul] using! (pert hS hr hL).mul (hh.const_add 1)
  have herr := hE _ hw (by
    filter_upwards [hp] with j hj
    obtain ⟨_,hjr,_,hjl,hjc⟩ := hj
    unfold widen perturb
    positivity)
  have hpen : Tendsto (fun j ↦ penalty (r j) (l j) (c j)) atTop (𝓝 0) := by
    have hlog : Tendsto (fun j ↦ c j * log (c j)) atTop (𝓝 0) := by
      simpa using! (Real.continuous_mul_log.tendsto _).comp hc
    have h := (((hgap.mul (hL.add hr)).div (hr.mul_const ε)
      (mul_pos hS hε).ne').mul hlog.neg)
    rw [neg_zero,mul_zero] at h
    refine h.congr' ?_
    filter_upwards [hp] with j hj
    obtain ⟨hj,hjr,_,hjl,_⟩ := hj
    simp only [penalty,c,Pi.div_apply]
    field_simp
  have h := (hB.div_const S).sub (((((Real.continuous_exp.tendsto 0).comp hpen).div (hr.const_mul 2)
    (by positivity)).mul hgap).mul (hD.add herr))
  have ht' : t < B / S - exp 0 / (2 * S) * (B - (A - ε)) * (1 + 0) := by
    rw [exp_zero]
    field_simp
    linarith
  filter_upwards [h.eventually (lt_mem_nhds ht'),hl,hp] with j hj hl' hp'
  obtain ⟨_,hjr,hle,hjl,hjc⟩ := hp'
  exact lt_of_lt_of_le hj (hl' (l j) (c j) hle hjc (by
    unfold c; rw [div_mul_cancel₀ _ (by positivity)]))

theorem pin (hS : 0 < S) (hn : Tendsto N atTop atTop)
    (hA : Tendsto (fun j ↦ N j * (S - M j)) atTop (𝓝 A))
    (hB : Tendsto (fun j ↦ N j * (S - r j)) atTop (𝓝 B))
    (hm : ∀ᶠ j in atTop, r j ≤ M j)
    (hD : Tendsto D atTop (𝓝 1))
    (hE : ∀ d : ℕ → ℝ, Tendsto d atTop (𝓝 0) → (∀ᶠ j in atTop, 0 ≤ d j) →
      Tendsto (fun j ↦ E j (d j)) atTop (𝓝 0))
    (hl : ∀ᶠ j in atTop, ∀ l c : ℝ, r j ≤ l → 0 < c → M j + c * (l + r j) ≤ l →
      N j * (S - r j) / S - exp (penalty (r j) l c) / (2 * r j) * (N j * (l - r j)) *
        (D j + E j (widen S (r j) l c)) ≤ G j)
    (hs : Tendsto s atTop (𝓝 S)) (hL : Tendsto L atTop (𝓝 S))
    (hu : ∀ᶠ j in atTop, r j ≤ s j ∧ M j ≤ L j ∧
      G j ≤ N j * (S - s j) / s j - (D j - E j (perturb S (s j) (L j))) / (2 * L j)*
        (N j * (L j - s j))) :
    Tendsto (fun j ↦ N j * (S - s j)) atTop (𝓝 B) ∧
    Tendsto (fun j ↦ N j * (S - L j)) atTop (𝓝 A) ∧
    Tendsto G atTop (𝓝 ((A + B) / (2 * S))) := by
  have hlo := trial_limit hS hn hA hB hm hD hE hl
  have hp := (hs.eventually (lt_mem_nhds hS)).and (hL.eventually (lt_mem_nhds hS))
  have he := hE _ (pert hS hs hL) (by
    filter_upwards [hp] with j hj
    exact div_nonneg (by positivity) (add_pos hj.2 hj.1).le)
  let c := fun j ↦ (D j - E j (perturb S (s j) (L j))) / (2 * L j)
  have hc : Tendsto c atTop (𝓝 (1 / (2 * S))) := by
    simpa only [sub_zero] using! ((hD.sub he).div (hL.const_mul 2) (by positivity))
  let U := fun j ↦ N j * (S - r j) / s j - c j * (N j * (M j - r j))
  have hU : Tendsto U atTop (𝓝 ((A + B) / (2 * S))) := by
    have hd : Tendsto (fun j ↦ N j * (M j - r j)) atTop (𝓝 (B - A)) :=
      (hB.sub hA).congr fun j ↦ by ring
    rw [show (A + B) / (2 * S) = B / S - 1 / (2 * S) * (B - A) by ring]
    exact (hB.div hs hS.ne').sub (hc.mul hd)
  have hcoeff : Tendsto (fun j ↦ (s j)⁻¹ - c j) atTop (𝓝 (1 / (2 * S))) := by
    rw [show 1 / (2 * S) = S⁻¹ - 1 / (2 * S) by ring]
    exact (hs.inv₀ hS.ne').sub hc
  let X := fun j ↦ N j * (s j - r j)
  let Y := fun j ↦ N j * (L j - M j)
  have hpos : ∀ᶠ j in atTop, 0 ≤ X j ∧ 0 ≤ Y j ∧
      0 ≤ (s j)⁻¹ - c j ∧ 0 ≤ c j ∧
      G j ≤ U j - ((s j)⁻¹ - c j) * X j - c j * Y j := by
    have h0 : 0 < 1 / (2 * S) := by positivity
    filter_upwards [hu,hn.eventually (eventually_gt_atTop 0),
      hcoeff.eventually (lt_mem_nhds h0),hc.eventually (lt_mem_nhds h0)]
      with j hj hjn h1 h2
    refine ⟨mul_nonneg hjn.le (sub_nonneg.mpr hj.1),mul_nonneg hjn.le
      (sub_nonneg.mpr hj.2.1),h1.le,h2.le,hj.2.2.trans_eq ?_⟩
    unfold U X Y c
    ring
  have hG : Tendsto G atTop (𝓝 ((A + B) / (2 * S))) := by
    refine tendsto_order.mpr ⟨hlo,fun t ht ↦ ?_⟩
    filter_upwards [hpos,hU.eventually (gt_mem_nhds ht)] with j hj h
    obtain ⟨hx,hy,hc1,hc2,hg⟩ := hj
    linarith [mul_nonneg hc1 hx,mul_nonneg hc2 hy]
  have hd := hU.sub hG
  rw [sub_self] at hd
  have hx : Tendsto X atTop (𝓝 0) := by
    have ht := hd.div hcoeff (by positivity)
    rw [zero_div] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    · exact hpos.mono fun j hj ↦ hj.1
    filter_upwards [hpos,hcoeff.eventually (lt_mem_nhds (by positivity : 0 < 1 / (2 * S)))]
      with j hj h
    obtain ⟨_,hy,_,hc2,hg⟩ := hj
    simp only [Pi.div_apply]
    exact (le_div_iff₀ h).mpr (by linarith [mul_nonneg hc2 hy])
  have hy : Tendsto Y atTop (𝓝 0) := by
    have ht := hd.div hc (by positivity)
    rw [zero_div] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    · exact hpos.mono fun j hj ↦ hj.2.1
    filter_upwards [hpos,hc.eventually (lt_mem_nhds (by positivity : 0 < 1 / (2 * S)))]
      with j hj h
    obtain ⟨hx,_,hc1,_,hg⟩ := hj
    simp only [Pi.div_apply]
    exact (le_div_iff₀ h).mpr (by linarith [mul_nonneg hc1 hx])
  have h1 := hB.sub hx
  have h2 := hA.sub hy
  rw [sub_zero] at h1 h2
  exact ⟨h1.congr fun j ↦ by unfold X; ring,h2.congr fun j ↦ by unfold Y; ring,hG⟩

end Asymptotics.FKMLGlobal.Uniform
