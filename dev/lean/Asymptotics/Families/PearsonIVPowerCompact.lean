module

public import Asymptotics.Families.PearsonIVPowerEscape
public import Asymptotics.Families.PearsonIVGaussianBound
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact Pearson IV search above every finite-power comparison

On a closed range of proper powers the modal width and the mode
bound all four chart coordinates. Limits outside the finite chart
contradict a strict improvement over the boundary comparisons.

## Deviations

The compactness argument requires both a positive gap above one
half and a finite upper power bound. The final attainment results
obtain these bounds from the data and the Gaussian comparison.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

open Inverse
variable {n : ℕ} {x : Fin n → ℝ} {B : ℝ}
variable {A C J : Set ℝ} {f : ℝ → ℝ} {b a v ν : ℝ}

def candidates (x : Fin n → ℝ) (C J : Set ℝ) (a v B : ℝ) :=
  {p : ℝ × P | p.1 ∈ Icc a v ∧ p.2 ∈ level x p.1 C B ∧ skew p.2 ∈ J}

theorem chart_bound (hn : 0 < n) (ha : 1 / 2 < a) :
    Bornology.IsBounded (candidates x C J a v B) := by
  let U := sqrt (2*v) * exp (1 - B/n)
  refine isBounded_iff_forall_norm_le.mpr
    ⟨max v (max (‖x‖ + exp (-(B/n)) + U) (max (U + 2*v*U) 1)), ?_⟩
  rintro ⟨m,μ,w,d,e⟩ ⟨⟨hm₁,hm₂⟩,⟨_,hw,⟨hd,hd'⟩,he,hb⟩,_⟩
  change a ≤ m at hm₁
  change m ≤ v at hm₂
  have hm := ha.trans_le hm₁
  have hm' : 0 < m := by linarith
  change 0 < w at hw
  change 0 < d at hd
  change d ≤ 1 at hd'
  change |e| = 1 at he
  let p : V := !₂[μ, d*w, m, -e*(1-d)/d]
  have hp : p ∈ proper := ⟨mul_pos hd hw, hm⟩
  obtain ⟨hwidth,ht⟩ := level_bound hn hp (show B ≤ value x p from hb)
  have hu : sqrt (2*p 2) * width p ≤ U :=
    mul_le_mul (sqrt_le_sqrt (mul_le_mul_of_nonneg_left hm₂ two_pos.le)) hwidth
      (width_pos hp).le (sqrt_nonneg _)
  have hdist : |mode p - μ| ≤ U := (loc_width hp).trans hu
  have hscale : d*w ≤ U := by
    refine le_trans ?_ hu
    apply le_of_sq_le_sq _ (mul_nonneg (sqrt_nonneg _) (width_pos hp).le)
    have h : 0 < 2 * p 2 := mul_pos two_pos hm'
    rw [mul_pow (sqrt _) _,sq_sqrt h.le,width_sq hp,Q_eq hp,mul_div_cancel₀ _ h.ne']
    exact le_add_of_nonneg_left (sq_nonneg _)
  have heq : |mode p - μ| = w * (1-d)/(2*m) := by
    change |μ - d*w*(-e*(1-d)/d)/(2*m) - μ| = _
    rw [sub_right_comm, sub_self, zero_sub, abs_neg, abs_div, abs_mul, abs_div, abs_mul (-e),
      abs_neg, he, abs_of_nonneg (sub_nonneg.mpr hd'), abs_of_pos hd, abs_of_pos (mul_pos hd hw),
      abs_of_pos (by positivity : 0 < 2*m)]
    field_simp
  rw [heq] at hdist
  have hW : w ≤ U + 2*v*U := by
    have hU : 0 ≤ U := by unfold U; positivity
    nlinarith [(div_le_iff₀ (by positivity : 0 < 2*m)).mp hdist]
  have hμ : |μ| ≤ ‖x‖ + exp (-(B/n)) + U := by
    convert (abs_sub (mode p) (mode p - μ)).trans (add_le_add ht ((loc_width hp).trans hu)) using 2
    change μ = mode p - (mode p - μ)
    ring
  simp only [Prod.norm_def,Real.norm_eq_abs,abs_of_pos hw,abs_of_pos hd,he,abs_of_pos hm']
  exact max_le_max hm₂ (max_le_max hμ (max_le_max hW (max_le hd' le_rfl)))

theorem chart_compact (hn : 0 < n) (hr : Region A C J f)
    (hb : Edges x A C J f b) (hlt : b < B) (ha' : 1 / 2 < a) (ha₀ : Icc a v ⊆ A) :
    IsCompact (candidates x C J a v B) := by
  apply Metric.isCompact_iff_isClosed_bounded.mpr
  refine ⟨IsSeqClosed.isClosed ?_,chart_bound hn ha'⟩
  intro z y hz hy
  let M (i : ℕ) := (z i).1
  let m := y.1
  let p (i : ℕ) := (z i).2
  let q := y.2
  have hm : Tendsto M atTop (𝓝 m) := hy.fst_nhds
  have hseq : Tendsto p atTop (𝓝 q) := hy.snd_nhds
  have hp (i : ℕ) : p i ∈ level x (M i) C B := (hz i).2.1
  have hjp (i : ℕ) : skew (p i) ∈ J := (hz i).2.2
  have hpM : ∀ᶠ i in atTop, M i ∈ A := .of_forall fun i ↦ ha₀ (hz i).1
  have hmk : m ∈ Icc a v := isClosed_Icc.mem_of_tendsto hm (.of_forall fun i ↦ (hz i).1)
  have ha := ha₀ hmk
  have hμ := hseq.fst_nhds
  have hw := hseq.snd_nhds.fst_nhds
  have hd := hseq.snd_nhds.snd_nhds.fst_nhds
  have he := hseq.snd_nhds.snd_nhds.snd_nhds
  have hpμ : ∀ᶠ i in atTop, (p i).1 ∈ C := .of_forall fun i ↦ (hp i).1
  have hpw : ∀ᶠ i in atTop, 0 < (p i).2.1 := .of_forall fun i ↦ (hp i).2.1
  have hpd : ∀ᶠ i in atTop, 0 < (p i).2.2.1 := .of_forall fun i ↦ (hp i).2.2.1.1
  have hpl : ∀ᶠ i in atTop, B ≤ scoreAt x (M i) (p i) := .of_forall fun i ↦ (hp i).2.2.2.2
  have ht := hr.closed.mem_of_tendsto hμ hpμ
  have hd0 := ge_of_tendsto hd (hpd.mono fun _ hi ↦ hi.le)
  have hd1 := le_of_tendsto hd (.of_forall fun i ↦ (hp i).2.2.1.2)
  have he1 : |q.2.2.2| = 1 := tendsto_nhds_unique he.abs
    (tendsto_const_nhds.congr' (.of_forall fun i ↦ (hp i).2.2.2.1.symm))
  rcases hd0.eq_or_lt with hz|hd'
  · exfalso
    have hh := hd.eventually (eventually_lt_nhds (by linarith : q.2.2.1 < 1))
    have hD : Tendsto (fun i ↦ (p i).2.2.1 / (1-(p i).2.2.1)) atTop (𝓝[>] 0) := by
      apply tendsto_nhdsWithin_iff.mpr
      refine ⟨?_, (hpd.and hh).mono fun _ hi ↦ div_pos hi.1 (sub_pos.mpr hi.2)⟩
      have h := hd.div (hd.const_sub 1) (by linarith)
      rw [← hz,zero_div] at h
      exact h
    have hW := hw.mul (hd.const_sub 1)
    have hwp := (hpw.and hh).mono fun _ hi ↦ mul_pos hi.1 (sub_pos.mpr hi.2)
    have hj : J = univ := by
      rcases hr.choices with h|⟨ν,h⟩
      · exact h
      have heq (i : ℕ) : |ν| * (p i).2.2.1 = 1 - (p i).2.2.1 := by
        have hh' := hjp i
        rw [h,Set.mem_singleton_iff] at hh'
        have hi := (hp i).2.2.1
        rw [← hh',skew,abs_div,abs_mul,abs_neg,(hp i).2.2.2.1,
          abs_of_nonneg (sub_nonneg.mpr hi.2),abs_of_pos hi.1,one_mul,
          div_mul_cancel₀ _ hi.1.ne']
      have hh' := tendsto_nhds_unique ((hd.const_mul |ν|).congr' (.of_forall heq))
        (hd.const_sub 1)
      rw [← hz,mul_zero,sub_zero] at hh'
      exact (zero_ne_one hh').elim
    apply inverse_escape hr hb hlt hm ha hpM hμ ht hpμ hj he1 hD hW hwp
    have he' : ∀ᶠ i in atTop, (p i).2.2.2 = q.2.2.2 := by
      filter_upwards [he.eventually (eventually_ne_nhds (show q.2.2.2 ≠ -q.2.2.2 by
        have hh : q.2.2.2 ≠ 0 := abs_pos.mp (he1.symm ▸ one_pos)
        exact fun h ↦ hh (by linarith)))] with i hi
      exact (abs_eq_abs.mp ((hp i).2.2.2.1.trans he1.symm)).resolve_right hi
    filter_upwards [he',hh,hpl] with i hi hj hk
    have hne := (sub_pos.mpr hj).ne'
    unfold scoreAt at hk
    convert hk using 3
    · unfold scale
      field_simp
    unfold skew
    rw [hi,div_div_eq_mul_div]
  have hν := (he.neg.mul (hd.const_sub 1)).div hd hd'.ne'
  have hj : skew q ∈ J := by
    have hc : IsClosed J := by
      rcases hr.choices with rfl|⟨ν,rfl⟩
      · exact isClosed_univ
      exact isClosed_singleton
    exact hc.mem_of_tendsto hν (.of_forall hjp)
  have hs := hd.mul hw
  rcases (ge_of_tendsto hw (hpw.mono fun _ hi ↦ hi.le)).eq_or_lt with hz|hw'
  · exfalso
    rw [← hz,mul_zero] at hs
    have hσ := tendsto_nhdsWithin_iff.mpr
      (show Tendsto (fun i ↦ scale (p i)) atTop (𝓝 0) ∧
          ∀ᶠ i in atTop, scale (p i) ∈ Ioi 0 from
        ⟨hs, (hpd.and hpw).mono fun _ hi ↦ mul_pos hi.1 hi.2⟩)
    exact finite_escape hr hb hlt hm ha hpM hμ ht hpμ hσ hν hj hpl
  have hl := score_limit (hr.proper _ ha) hm hν hμ hs (mul_pos hd' hw') x
  exact ⟨hmk,⟨ht,hw',⟨hd',hd1⟩,he1,ge_of_tendsto hl hpl⟩,hj⟩

end Power

end
end Asymptotics.PearsonIV.Mixed
end
