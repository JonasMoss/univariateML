module

public import Asymptotics.Families.PearsonIVInverseCorner
public import Asymptotics.Families.PearsonIVPartition
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exclusion of Pearson IV escapes at fixed power

Above every accessible boundary comparison, a sequence of fits
cannot collapse at bounded skew and cannot reach either infinite
skew endpoint. The endpoint analysis splits by whether the product
of scale and absolute skew stays positive or vanishes.

## Deviations

The comparisons are strict in these compactness lemmas. The final
attainment theorem also allows a finite fit tied with a best excluded
limit, since either it is maximal or it admits a strict improvement.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {ι : Type*} {l : Filter ι} [l.NeBot] {n : ℕ} {x : Fin n → ℝ}
variable {m e t h B w ν : ℝ} {C : Set ℝ} {D W M N : ι → ℝ}

/-- The comparisons use log likelihood at finite skew and the
ordinary likelihood at the inverse gamma endpoints. -/
structure Above (x : Fin n → ℝ) (C : Set ℝ) (m h B : ℝ) : Prop where
  margins : ∀ t ∈ C, 0 ≤ margin x t m
  finite : ∀ t ∈ C, margin x t m = 0 → ∀ ν, Collapse.face x t (ν * h) m ν < B
  inverse : ∀ t ∈ C, ∀ e, |e| = 1 → ∀ w > 0, Vlike x t e m w < exp B
  joint : ∀ t ∈ C, margin x t m = 0 → ∀ e, |e| = 1 → corner x m e t h < exp B

theorem skew_cont (hm : 1 / 2 < m) : Continuous (normalizer m) := by
  have hc : Continuous (fun ν : ℝ ↦ (!₂[0, 1, m, ν] : V)) := by
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact continuous_const
    · exact continuous_const
    · exact continuous_const
    exact continuous_id
  apply continuous_iff_continuousAt.mpr
  intro ν
  exact (partition_smooth (p := !₂[0,1,m,ν]) hm).continuousAt.comp
    (f := fun a : ℝ ↦ (!₂[0, 1, m, a] : V)) (hc.continuousAt (x := ν))

theorem finite_escape (hm : 1 / 2 < m) (hc : Policy C m h) (hb : Above x C m h B)
    (hμ : Tendsto M l (𝓝 t)) (ht : t ∈ C) (hc' : ∀ᶠ i in l, M i ∈ C)
    (hs : Tendsto W l (𝓝[>] 0)) (hν : Tendsto N l (𝓝 ν))
    (hl : ∀ᶠ i in l, B ≤ logLik x (M i) (W i) m (N i)) : False := by
  have hlim : Tendsto
      (fun i ↦ Collapse.smoothPart x t (N i*h) m (N i) (M i) (W i)) l
      (𝓝 (Collapse.face x t (ν*h) m ν)) := by
    have hz := (((skew_cont hm).tendsto ν).comp hν).log (normalizer_pos hm _).ne'
    unfold Collapse.face Collapse.smoothPart
    apply tendsto_finsetSum
    intro i _
    by_cases hi : x i = t
    · simp only [Collapse.remainder, hi, ne_eq, not_true_eq_false, ite_false,
        Collapse.central, tilt]
      have ha := (hν.mul_const h).neg
      exact ((((ha.pow 2).const_add 1).log (by positivity)).neg.mul_const m |>.sub
        ((continuous_arctan.tendsto _ |>.comp ha).mul hν)).sub hz
    have hne := sub_ne_zero.mpr hi
    simp only [Collapse.remainder, ite_eq_left hi]
    have ha := hμ.const_sub (x i)
    have hs' := tendsto_nhds_of_tendsto_nhdsWithin hs
    have hd := ((hs'.pow 2).add (ha.pow 2)).log (by positivity)
    have ht' := (continuous_arctan.tendsto _).comp (hs'.div ha hne)
    exact ((hd.neg.mul_const m).sub ((ht'.const_sub _).mul hν)).sub hz
  have hu : ∀ᶠ i in l, B ≤ Collapse.smoothPart x t (N i*h) m (N i) (M i) (W i) +
      margin x t m * log (W i) := by
    filter_upwards [hμ.eventually (Collapse.eventually_near x t), hl, hc',
      hs.eventually self_mem_nhdsWithin] with i hi hi' hj hk
    refine hi'.trans (Collapse.upper hk hi ?_)
    rcases hc.center with he|⟨he,hh⟩
    · rw [he, ← mul_div_assoc, mul_one]
      exact Collapse.central_max hm _ _
    rw [he, hh _ ht _ hj, sub_self, zero_div, mul_zero]
  rcases (hb.margins _ ht).eq_or_lt with he|he
  · simp only [← he,zero_mul,add_zero] at hu
    exact (hb.finite _ ht he.symm ν).not_ge (ge_of_tendsto hlim hu)
  obtain ⟨i,hi,hj,hk⟩ := (hu.and ((hlim.eventually (eventually_lt_nhds (lt_add_one _))).and
    ((Real.tendsto_log_nhdsGT_zero.comp hs).eventually (eventually_lt_atBot
      ((B - Collapse.face x t (ν*h) m ν - 1) / margin x t m))))).exists
  have hh := (lt_div_iff₀' he).mp hk
  dsimp only [Function.comp_apply] at hh
  linarith

theorem inverse_escape (hm : 1 / 2 < m) (hc : Policy C m h) (hb : Above x C m h B)
    (hμ : Tendsto M l (𝓝 t)) (ht : t ∈ C) (hc' : ∀ᶠ i in l, M i ∈ C)
    (he : |e| = 1) (hd : Tendsto D l (𝓝[>] 0)) (hw : Tendsto W l (𝓝 w))
    (hp : ∀ᶠ i in l, 0 < W i)
    (hl : ∀ᶠ i in l, B ≤ logLik x (M i) (D i * W i) m (-e / D i)) : False := by
  have hw' : 0 ≤ w := ge_of_tendsto hw (hp.mono fun _ hh ↦ hh.le)
  rcases hw'.eq_or_lt with rfl|hpos
  · have hwz : Tendsto W l (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hw, hp⟩
    have hu : ∀ᶠ i in l, exp B ≤ product x m e (D i) (W i) t (M i) h *
        exp (margin x t m * log (W i)) := by
      filter_upwards [hl,hp,hd.eventually self_mem_nhdsWithin,hc'] with i hi hj hk hh
      exact (exp_le_exp.mpr hi).trans (upper hc hm he hk hj ht hh x)
    have hh := product_limit hm he hd hwz hμ x h
    rcases (hb.margins _ ht).eq_or_lt with hk|hk
    · simp only [← hk, zero_mul, exp_zero, mul_one] at hu
      exact (hb.joint _ ht hk.symm _ he).not_ge (ge_of_tendsto hh hu)
    have hz := Tendsto.pos_mul_atBot hk tendsto_const_nhds (tendsto_log_nhdsGT_zero.comp hwz)
    have hzero := ge_of_tendsto (hh.mul (tendsto_exp_atBot.comp hz)) hu
    rw [mul_zero] at hzero
    exact (exp_pos _).not_ge hzero
  exact (hb.inverse _ ht _ he _ hpos).not_ge (ge_of_tendsto (limit hm he hd hw hp hpos hμ x)
    (hl.mono fun _ hi ↦ exp_le_exp.mpr hi))

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
