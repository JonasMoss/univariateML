module

public import Asymptotics.Families.PearsonIVInverseEscape
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact superlevels for Pearson IV with free skew and scale

Write the width coordinate as scale times one plus absolute skew.
Height and distance bounds control this coordinate and the original
location. Inverse skew is represented by a bounded coordinate d
with d = 0 excluded by the endpoint comparisons.

## Deviations

The chart has two representations at zero skew. The fixed power
is strictly above one half. Compactness is proved for levels which
strictly beat all accessible boundary values.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Inverse

variable {n : ℕ} {x : Fin n → ℝ} {m h B : ℝ} {C : Set ℝ}

/-- Location, width, compact skew coordinate and orientation. -/
abbrev P := ℝ × ℝ × ℝ × ℝ

def scale (p : P) := p.2.2.1 * p.2.1

def skew (p : P) := -p.2.2.2 * (1 - p.2.2.1) / p.2.2.1

def scoreAt (x : Fin n → ℝ) (m : ℝ) (p : P) := logLik x p.1 (scale p) m (skew p)

def level (x : Fin n → ℝ) (m : ℝ) (C : Set ℝ) (B : ℝ) :=
  {p : P | p.1 ∈ C ∧ 0 < p.2.1 ∧ p.2.2.1 ∈ Ioc 0 1 ∧ |p.2.2.2| = 1 ∧ B ≤ scoreAt x m p}

theorem repr (μ ν : ℝ) {σ : ℝ} (hs : 0 < σ) :
    ∃ p : P, p.1 = μ ∧ 0 < p.2.1 ∧ p.2.2.1 ∈ Ioc 0 1 ∧ |p.2.2.2| = 1 ∧
      scale p = σ ∧ skew p = ν := by
  obtain ⟨e,he,he'⟩ : ∃ e : ℝ, |e| = 1 ∧ -e * |ν| = ν := by
    rcases le_total 0 ν with h|h
    · exact ⟨-1, by simp, by simp [abs_of_nonneg h]⟩
    exact ⟨1, abs_one, by simp [abs_of_nonpos h]⟩
  refine ⟨(μ,σ * (1 + |ν|),1 / (1 + |ν|),e),rfl,by dsimp; positivity,
    ⟨by dsimp; positivity,?_⟩,he,?_,?_⟩
  · dsimp
    rw [div_le_iff₀ (by positivity)]
    linarith [abs_nonneg ν]
  · unfold scale
    dsimp
    field_simp
  unfold skew
  dsimp
  convert he' using 1
  field_simp
  ring

private theorem bounded (hn : 0 < n) (hm : 1 / 2 < m) :
    Bornology.IsBounded (level x m C B) := by
  have hm' : 0 < m := by linarith
  let U := sqrt (2*m) * exp (1 - B/n)
  apply isBounded_iff_forall_norm_le.mpr
  refine ⟨max (‖x‖ + exp (-(B/n)) + U) (max (U + 2*m*U) 1), ?_⟩
  rintro ⟨μ,w,d,e⟩ ⟨_,hw,⟨hd,hd'⟩,he,hb⟩
  change 0 < w at hw
  change 0 < d at hd
  change d ≤ 1 at hd'
  change |e| = 1 at he
  let p : V := !₂[μ, d*w, m, -e*(1-d)/d]
  have hp : p ∈ proper := ⟨mul_pos hd hw, hm⟩
  have hne : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨i,_,hmax⟩ := Finset.exists_max_image Finset.univ (fun j ↦ L (x j) p)
    Finset.univ_nonempty
  have hle : B / n ≤ L (x i) p := by
    rw [div_le_iff₀' (by positivity)]
    change B ≤ ∑ j, L (x j) p at hb
    refine hb.trans ?_
    simpa only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
      using Finset.sum_le_sum hmax
  have hwidth : width p ≤ exp (1 - B/n) := by
    rw [← log_le_iff_le_exp (width_pos hp)]
    linarith [height hp,peak hp (x i)]
  have hu : sqrt (2*p 2) * width p ≤ U :=
    mul_le_mul_of_nonneg_left hwidth (sqrt_nonneg _)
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
  have hW : w ≤ U + 2*m*U := by linarith [(div_le_iff₀ (by positivity : 0 < 2*m)).mp hdist]
  have hloc : |x i - mode p| ≤ exp (-(B/n)) := by
    by_cases h : x i = mode p
    · rw [h, sub_self, abs_zero]
      exact (exp_pos _).le
    rw [← log_le_iff_le_exp (abs_pos.mpr (sub_ne_zero.mpr h))]
    linarith [distance hp h]
  have hx : |x i| ≤ ‖x‖ := by rw [← Real.norm_eq_abs]; exact norm_le_pi_norm x i
  have ht : |mode p| ≤ ‖x‖ + exp (-(B/n)) := by
    convert (abs_sub (x i) (x i - mode p)).trans (add_le_add hx hloc) using 2
    ring
  have ha : |μ| ≤ ‖x‖ + exp (-(B/n)) + U := by
    convert (abs_sub (mode p) (mode p - μ)).trans (add_le_add ht ((loc_width hp).trans hu)) using 2
    change μ = mode p - (mode p - μ)
    ring
  simp only [Prod.norm_def,Real.norm_eq_abs,abs_of_pos hw,abs_of_pos hd,he]
  exact max_le_max ha (max_le_max hW (max_le hd' le_rfl))

theorem score_cont (hm : 1 / 2 < m) {p : P} (hd : 0 < p.2.2.1) (hw : 0 < p.2.1)
    (x : Fin n → ℝ) : ContinuousAt (scoreAt x m) p := by
  have hs : 0 < scale p := mul_pos hd hw
  have hsc : Continuous scale := by unfold scale; fun_prop
  have hsk : ContinuousAt skew p := by unfold skew; fun_prop (disch := exact hd.ne')
  unfold scoreAt logLik
  unfold ContinuousAt
  apply tendsto_finsetSum
  intro j _
  have hz := ((hsc.tendsto p).log hs.ne')
  have hn := ((skew_cont hm).tendsto (skew p)).comp hsk.tendsto
  have hu := ((continuous_fst.tendsto p).const_sub (x j)).div (hsc.tendsto p) hs.ne'
  have ht := (continuous_arctan.tendsto _).comp hu
  exact ((((hu.pow 2).const_add 1).log (by positivity)).neg.mul_const m |>.sub
    (ht.mul hsk.tendsto)).sub (hz.add (hn.log (normalizer_pos hm _).ne'))

theorem compact (hn : 0 < n) (hm : 1 / 2 < m) (hc : Policy C m h)
    (hb : Above x C m h B) : IsCompact (level x m C B) := by
  apply Metric.isCompact_iff_isClosed_bounded.mpr
  refine ⟨IsSeqClosed.isClosed ?_,bounded hn hm⟩
  intro p q hp hq
  have hμ := hq.fst_nhds
  have hw := hq.snd_nhds.fst_nhds
  have hd := hq.snd_nhds.snd_nhds.fst_nhds
  have he := hq.snd_nhds.snd_nhds.snd_nhds
  have hpμ : ∀ᶠ i in atTop, (p i).1 ∈ C := .of_forall fun i ↦ (hp i).1
  have hpw : ∀ᶠ i in atTop, 0 < (p i).2.1 := .of_forall fun i ↦ (hp i).2.1
  have hpd : ∀ᶠ i in atTop, 0 < (p i).2.2.1 := .of_forall fun i ↦ (hp i).2.2.1.1
  have hpl : ∀ᶠ i in atTop, B ≤ scoreAt x m (p i) := .of_forall fun i ↦ (hp i).2.2.2.2
  have ht := hc.closed.mem_of_tendsto hμ hpμ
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
    apply inverse_escape hm hc hb hμ ht hpμ he1 hD hW hwp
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
  have hs := hd.mul hw
  rcases (ge_of_tendsto hw (hpw.mono fun _ hi ↦ hi.le)).eq_or_lt with hz|hw'
  · exfalso
    rw [← hz,mul_zero] at hs
    have hσ := tendsto_nhdsWithin_iff.mpr
      (show Tendsto (fun i ↦ scale (p i)) atTop (𝓝 0) ∧
          ∀ᶠ i in atTop, scale (p i) ∈ Ioi 0 from
        ⟨hs, (hpd.and hpw).mono fun _ hi ↦ mul_pos hi.1 hi.2⟩)
    have hν := (he.neg.mul (hd.const_sub 1)).div hd hd'.ne'
    exact finite_escape hm hc hb hμ ht hpμ hσ hν hpl
  exact ⟨ht,hw',⟨hd',hd1⟩,he1,ge_of_tendsto ((score_cont hm hd' hw' x).tendsto.comp hq) hpl⟩

end Inverse

end
end Asymptotics.PearsonIV.Mixed
end
