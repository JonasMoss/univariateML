module

public import Asymptotics.Families.FKMLContactFit
public import Asymptotics.Families.FKMLSlowExpansion
public import Asymptotics.Families.FKMLSlowWindow
public import Asymptotics.Basic.RelativeArgmax
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scalar likelihood comparison opposite a fixed FKML contact

Issue #142. Location, scale and the left shape are held at truth.
A bounded score projection provides the trial. The maximizing fit only
needs consistency, since the upper error is relative to its squared step.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

def oppositeOnly : Free := ⟨false,false,false,true⟩

namespace Regular
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {r : ℝ} (hr : r ∈ Ico (-1:ℝ) (1/2)) {Q : ℕ → Ω → Chart}

def info (r : ℝ) := ∫ p, (rightScore 1 r p)^2 ∂unitLaw

def project (r z : ℝ) :=
  if r = -1 then max 0 (z / info r) else z / info r

def cost (r z x : ℝ) := info r * x^2 / 2 - z*x

theorem continuous_project (r : ℝ) : Continuous (project r) := by
  unfold project
  split <;> fun_prop

theorem project_nonneg (z : ℝ) (h : r = -1) : 0 ≤ project r z := by
  simp [project,h]

include hr in
theorem growth (z x : ℝ) (hx : r = -1 → 0 ≤ x) :
    info r / 2 * (x-project r z)^2 ≤ cost r z x - cost r z (project r z) := by
  have hi : 0 < info r := rightScore_contact_pos hr.2
  have he : info r / 2 * (x-z/info r)^2 = cost r z x - cost r z (z/info r) := by
    unfold cost
    field_simp
    ring
  unfold project
  split
  · rename_i h
    rcases le_total 0 z with hz|hz
    · rw [max_eq_right (div_nonneg hz hi.le),he]
    rw [max_eq_left (div_nonpos_of_nonpos_of_nonneg hz hi.le)]
    unfold cost
    linarith only [mul_nonpos_of_nonpos_of_nonneg hz (hx h)]
  exact he.le

include hr in
private theorem trial_bounds {R : ℝ} :
    ∀ᶠ n : ℕ in atTop, ∀ v : ℝ, |v| ≤ R → (r = -1 → 0 ≤ v) →
      move (trueParam 1 r) ((v / √(n:ℝ)) • slowAxis) ∈ holds r oppositeOnly := by
  have hl : Tendsto (fun n : ℕ ↦ R / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  obtain ⟨d,hd,hd'⟩ : ∃ d > (0:ℝ), d < 1-r ∧ (r = -1 ∨ d < r+1) := by
    rcases hr.1.eq_or_lt with h|h
    · exact ⟨1,one_pos,by linarith,Or.inl h.symm⟩
    obtain ⟨d,hd,hd'⟩ := exists_between (lt_min (by linarith [hr.2] : 0 < 1-r)
      (by linarith : 0 < r+1))
    exact ⟨d,hd,(lt_min_iff.mp hd').1,Or.inr (lt_min_iff.mp hd').2⟩
  filter_upwards [hl.eventually_lt_const hd] with n hn v hv h
  have he : |v / √(n:ℝ)| < d := by
    rw [abs_div,abs_of_nonneg (sqrt_nonneg _)]
    exact (div_le_div_of_nonneg_right hv (sqrt_nonneg _)).trans_lt hn
  have hb : r+v/√(n:ℝ) ∈ Icc (-1:ℝ) 1 := by
    refine ⟨?_,by linarith only [hd'.1,(abs_lt.mp he).2]⟩
    rcases hd'.2 with hu|hu
    · exact le_add_of_nonneg_right (div_nonneg (h hu) (sqrt_nonneg _)) |>.trans' hr.1
    linarith only [hu,(abs_lt.mp he).1]
  simpa [holds,domain,trueParam,move,oppositeOnly,slowAxis] using hb

def realTotal (r : ℝ) (n : ℕ) (w : Ω) (d : ℝ) :=
  ∑ i ∈ Finset.range n, logAt (trueParam 1 r) (s.obs i w) (d • slowAxis)

theorem expansion_eq (r : ℝ) {n : ℕ} (hn : 0 < n) (w : Ω) (d : ℝ) :
    (∑ i ∈ Finset.range n, residual (trueParam 1 r) (d • slowAxis) (s.obs i w)) +
      n * info r * d^2 / 2 =
    realTotal s r n w d - realTotal s r n w 0 +
      cost r (normalizedScore s (rightScore 1 r) n w) (√(n:ℝ)*d) := by
  simp only [FKMLRegular.residual,real_inner_smul_right,slow_inner,Finset.sum_sub_distrib,← Finset.mul_sum,
    realTotal,zero_smul,cost,normalizedScore,smul_eq_mul,mul_pow,sq_sqrt (Nat.cast_nonneg n),
    trueParam]
  field_simp
  ring

variable [IsProbabilityMeasure P]

include hr in
theorem comparison (h : GlobalFit s r oppositeOnly Q) {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      let Z := normalizedScore s (rightScore 1 r) n w
      let v := project r Z
      let x := √(n:ℝ) * ((Q n w).2.2 - r)
      |v| ≤ R → info r / 2 * (x-v)^2 ≤ ε * (1 + x^2) := by
  let η := ε / (1+R^2)
  have hη : 0 < η := by unfold η; positivity
  have hη₁ : η ≤ ε := div_le_self he.le (le_add_of_nonneg_right (sq_nonneg R))
  have hη₂ : η*R^2 ≤ ε := by
    unfold η
    rw [div_mul_eq_mul_div,div_le_iff₀ (by positivity)]
    linarith
  have hr' : r ∈ Icc (-1:ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  let q := trueParam 1 r
  have hq : q ∈ domain := (truth_mem hr' oppositeOnly).1
  have ha : q.2.1 ∈ Ioc (1/2:ℝ) 1 := by norm_num [q,trueParam]
  obtain ⟨a,ha',hquad⟩ := slow_expansion_closed s hq.1 ha hr hR hη
  have hl : Tendsto (fun n : ℕ ↦ R / √(n:ℝ)) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [fit_tendsto s hr' h,h,sample_interior s,hquad,all_slow_windows s hq.1 hr.2]
    with w hw hfit hi hQ hW
  have hc := Metric.tendsto_nhds.mp hw.snd_nhds.snd_nhds a ha'
  filter_upwards [eventually_ge_atTop 3,hc,hQ,hW R,trial_bounds hr (R:=R),
    hl.eventually_lt_const ha'] with n hn hclose hu hwin htrial hsmall Z v x hv
  have hn' : 0 < n := by omega
  let d := (Q n w).2.2 - r
  let e := v / √(n:ℝ)
  have hfe := hfit n hn
  have hmove : move q (d • slowAxis) = Q n w := by
    have hm : (Q n w).1.1 = 1 := hfe.1.2.1 rfl
    have hs : (Q n w).1.2 = 1 := hfe.1.2.2.1 rfl
    have ht : (Q n w).2.1 = 1 := hfe.1.2.2.2.1 rfl
    simp [move,q,trueParam,d,slowAxis,Prod.ext_iff,hm,hs,ht]
  have he' : |e| ≤ R / √(n:ℝ) := by
    rw [show e = _ from rfl,abs_div,abs_of_nonneg (sqrt_nonneg _)]
    exact div_le_div_of_nonneg_right hv (sqrt_nonneg _)
  have hmem := htrial v hv (project_nonneg Z)
  have hpos := hwin (e • slowAxis) (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis])
    (by simpa [norm_smul,norm_slowAxis] using he') hmem.1
  have hmax : logTotal s r n w (move q (e • slowAxis)) ≤ logTotal s r n w (Q n w) := hfe.2 hmem
  rw [← observed_eq s hq hi n,← hmove] at hmax
  have hreal {u : ℝ} (hp : ∀ i < n, 0 < density (physical q (s.obs i w)) (move q (u • slowAxis))) :
      extendedTotal (observed s hq) logE n w (move q (u • slowAxis)) = ↑(realTotal s r n w u) :=
    total_real (observed s hq) n w _ hp
  rw [hreal hpos] at hmax
  have hdom : move q (d • slowAxis) ∈ domain := hmove.symm ▸ hfe.1.1
  have hp := total_positive (observed s hq) n w hdom
    (ne_bot_of_gt (lt_of_lt_of_le (EReal.bot_lt_coe _) hmax))
  rw [hreal hp,EReal.coe_le_coe_iff] at hmax
  rw [Real.dist_eq] at hclose
  have hU := (hu d hclose.le).1 hdom hp
  have hL := (hu e (he'.trans hsmall.le)).2 he'
  have hx : r = -1 → 0 ≤ x := by
    intro hr0
    exact mul_nonneg (sqrt_nonneg _) (sub_nonneg.mpr (hr0 ▸ hfe.1.1.2.2.1))
  have hxe : √(n:ℝ)*e = v := mul_div_cancel₀ _ (by positivity)
  have aux (y : ℝ) : (n:ℝ)*y^2 = (√(n:ℝ)*y)^2 := by rw [mul_pow,sq_sqrt (by positivity)]
  change _ + n * info r * d^2 / 2 ≤ _ at hU
  change -(_ + n * info r * e^2 / 2) ≤ _ at hL
  rw [expansion_eq s r hn' w d,aux d] at hU
  rw [expansion_eq s r hn' w e,aux e,hxe] at hL
  have hη₃ := (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (abs_nonneg v) hv 2) hη.le).trans hη₂
  rw [sq_abs] at hη₃
  have hg := growth hr Z x hx
  change info r / 2 * (x-v)^2 ≤ cost r Z x - cost r Z v at hg
  change realTotal s r n w d - _ + cost r Z x ≤ η * x^2 at hU
  change -(realTotal s r n w e - _ + cost r Z v) ≤ η * v^2 at hL
  linarith only [hU,hL,hmax,hg,hη₃, mul_le_mul_of_nonneg_right hη₁ (sq_nonneg x)]

end Regular
end Asymptotics.FKMLContact
