module
public import Asymptotics.Families.LeftGB2MovingKink
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftGB2CompactExperiment
open LeftGB2SharpCorner LeftGB2MovingMiddle LeftGB2MovingKink LeftGB2SmoothLimit LeftGB2KinkLimit LeftGB2LimitFaces
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin

/-- The completed finite-width/opposite-rate experiment. The contact T
is common across the smooth, gamma, and double-Pareto charts. At the
sharp corner only T≤0 is admissible (gain T); T>0 is excluded. -/
noncomputable def localGain (x : ℕ→ℝ) (L D T : ℝ) : ℝ :=
  if 0<L then
    if 0<D then smooth x L (T/L-log (1+L/D)) (L/D)
    else gammaFace x L (T/L)
  else if 0<D then criterion x D⁻¹ T
  else T

theorem ratio_eq {ell q : ℝ} (he : 0<ell) (hq : 0<q) : ell/(ell/q)=q := by field_simp [he.ne',hq.ne']

theorem middle_chart {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {L D t : ℝ} (hL : 0<L) (hD : 0<D)
    (he : Tendsto ell atTop (𝓝 L)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L D t)) := by
  have hQ : 0<L/D := div_pos hL hD
  have hq : Tendsto q atTop (𝓝 (L/D)) := by
    apply (he.div hd hD.ne').congr'
    filter_upwards [he0,hq0] with n hn hqn
    exact ratio_eq hn hqn
  have hz := (ht.div he hL.ne').sub ((hq.const_add 1).log (by positivity : 1+L/D≠0))
  simpa [adjRace,localGain,hL,hD] using middle_moving hx hg hL hQ he hz hq

theorem gamma_chart {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {L t : ℝ} (hL : 0<L)
    (he : Tendsto ell atTop (𝓝 L)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 0))
    (ht : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L 0 t)) := by
  have hd' : Tendsto (fun n ↦ ell n/q n) atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hd,(he0.and hq0).mono fun _ h ↦ div_pos h.1 h.2⟩
  have hq : Tendsto q atTop atTop := by
    apply (he.pos_mul_atTop hL (tendsto_inv_nhdsGT_zero.comp hd')).congr'
    filter_upwards [he0,hq0] with n hn hqn
    change ell n*(ell n/q n)⁻¹=q n
    rw [← div_eq_mul_inv,ratio_eq hn hqn]
  have hq1 : Tendsto (fun n ↦ log (1+(q n)⁻¹)) atTop (𝓝 0) := by
    have H := ((tendsto_inv_atTop_zero.comp hq).const_add 1).log (by norm_num)
    simpa using H
  have hz := (ht.div he hL.ne').sub hq1
  rw [sub_zero] at hz
  have H := gamma_moving hx hg hL he hz hq
  simp only [localGain,if_pos hL,lt_irrefl,if_false] 
  apply H.congr'
  filter_upwards [hq0] with n hqn
  unfold adjRace
  congr 1
  change T n/ell n-log (1+(q n)⁻¹)-log (q n)=T n/ell n-log (1+q n)
  rw [sub_sub,← log_mul (by positivity) hqn.ne',
    show (1+(q n)⁻¹)*q n=1+q n by field_simp [hqn.ne']; ring]

theorem kink_chart {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {D t : ℝ} (hD : 0<D)
    (he : Tendsto ell atTop (𝓝 0)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x 0 D t)) := by
  have hq : Tendsto q atTop (𝓝 0) := by
    have H := he.div hd hD.ne'
    rw [zero_div] at H
    apply H.congr'
    filter_upwards [he0,hq0] with n hn hqn
    exact ratio_eq hn hqn
  let β (n : ℕ) := q n/ell n
  have hb : Tendsto β atTop (𝓝 D⁻¹) := by
    apply (hd.inv₀ hD.ne').congr
    intro n
    rw [inv_div]
  let t' (n : ℕ) := T n-ell n*log (1+q n)
  have ht' : Tendsto t' atTop (𝓝 t) := by
    have H := ht.sub (he.mul ((hq.const_add 1).log (by norm_num)))
    simpa [t'] using H
  have H := kink_moving hx hg (inv_pos.mpr hD) hq hb ht' hq0
  simp only [localGain,lt_irrefl,if_false,if_pos hD]
  apply H.congr'
  filter_upwards [he0,hq0] with n hn hqn
  unfold adjRace β t'
  rw [ratio_eq hqn hn]
  congr 1
  field_simp [hn.ne']

/-- All converging positive finite local coordinate paths with a
nonsharp limiting width or opposite-tail inverse rate have their
actual finite likelihood gain converge to the completed experiment. -/
theorem finite_coordinates {x : ℕ→ℝ} (hx : ∀ j,0<x j) (hg : (headTail x).1∈goodTail)
    {ell q T : ℕ→ℝ} {L D t : ℝ} (hL : 0≤L) (hD : 0≤D) (h : 0<L∨0<D)
    (he : Tendsto ell atTop (𝓝 L)) (hd : Tendsto (fun n ↦ ell n/q n) atTop (𝓝 D))
    (ht : Tendsto T atTop (𝓝 t)) (he0 : ∀ᶠ n in atTop,0<ell n) (hq0 : ∀ᶠ n in atTop,0<q n) :
    Tendsto (fun n ↦ adjRace n x (ell n) (T n) (q n)) atTop (𝓝 (localGain x L D t)) := by
  rcases eq_or_lt_of_le hL with hL|hL
  · have hD' : 0<D := h.resolve_left (by rw [← hL]; exact lt_irrefl _)
    rw [← hL] at he ⊢
    exact kink_chart hx hg hD' he hd ht he0 hq0
  · rcases eq_or_lt_of_le hD with hD|hD
    · rw [← hD] at hd ⊢
      exact gamma_chart hx hg hL he hd ht he0 hq0
    · exact middle_chart hx hg hL hD he hd ht he0 hq0

#print axioms finite_coordinates
end Asymptotics.LeftGB2CompactExperiment
