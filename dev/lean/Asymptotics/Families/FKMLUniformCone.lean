module

public import Asymptotics.Families.FKMLUniformSingle
public import Asymptotics.Families.FKMLStrongSelection
import all Asymptotics.Families.FKMLUniformNegative
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform FKML with free location and scale

Solve the limiting shape experiment for any subset of free shapes.
The endpoint coordinates are independent constraints in this chart.

## Deviations
These deterministic results concern the limiting criterion. Applying the
stability and selection results to fitted shapes requires likelihood and
derivative bounds.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
namespace Asymptotics.FKMLGlobal.Uniform.Cone

/-- Minus the correlation between the two shape scores. -/
def r := π ^ 2 / 6 - 1

theorem bounds : 0 < r ∧ r < 1 := by
  unfold r
  constructor
  · nlinarith [Real.pi_gt_three]
  · nlinarith [Real.pi_pos, Real.pi_lt_d2]

private theorem det_pos : 0 < 1 - r ^ 2 := by
  nlinarith [bounds.1, bounds.2]

def axis (x y : ℝ) := max 0 (max x ((x + r * y) / (1 - r ^ 2)))

private theorem fixed (x y : ℝ) : axis x y = max 0 (x + r * axis y x) := by
  let a := (x + r * y) / (1 - r ^ 2)
  let b := (y + r * x) / (1 - r ^ 2)
  have ha : a = x + r * b := by
    unfold a b
    field_simp [det_pos.ne']
    ring
  have hb : x + r * y = (1 - r ^ 2) * a := by
    unfold a
    rw [mul_div_cancel₀ _ det_pos.ne']
  change max 0 (max x a) = max 0 (x + r * max 0 (max y b))
  apply le_antisymm
  · refine max_le (le_max_left _ _) ((max_le ?_ ?_).trans (le_max_right _ _))
    · exact le_add_of_nonneg_right (mul_nonneg bounds.1.le (le_max_left _ _))
    · rw [ha]
      exact add_le_add_right (mul_le_mul_of_nonneg_left
        ((le_max_right _ _).trans (le_max_right _ _)) bounds.1.le) _
  refine max_le (le_max_left _ _) ?_
  rcases le_total (max y b) 0 with h|h
  · rw [max_eq_left h, mul_zero, add_zero]
    exact (le_max_left _ _).trans (le_max_right _ _)
  rw [max_eq_right h]
  rcases le_total y b with h'|h'
  · rw [max_eq_right h', ← ha]
    exact (le_max_right _ _).trans (le_max_right _ _)
  rw [max_eq_left h', hb]
  rcases le_total a 0 with h0|h0
  · exact (mul_nonpos_of_nonneg_of_nonpos det_pos.le h0).trans (le_max_left _ _)
  exact (mul_le_of_le_one_left h0 (sub_le_self _ (sq_nonneg r))).trans
    ((le_max_right _ _).trans (le_max_right _ _))

abbrev Pair := Bool → ℝ

def feasible (f : Bool → Bool) : Set Pair :=
  {v | ∀ b, 0 ≤ v b ∧ (f b = false → v b = 0)}

def solution (f : Bool → Bool) (z : Pair) : Pair := fun b ↦
  if f b then 4 * (if f (!b) then axis (z b) (z (!b)) else max 0 (z b)) else 0

def gradient (z v : Pair) (b : Bool) := z b - (v b - r * v (!b)) / 4

def energy (v : Pair) :=
  (v false ^ 2 + v true ^ 2 - 2 * r * v false * v true) / 4

def objective (z v : Pair) := z false * v false + z true * v true - energy v / 2

variable (f : Bool → Bool) (z : Pair)

theorem continuous_solution : Continuous (solution f) := by
  apply continuous_pi
  intro b
  unfold solution axis
  split_ifs <;> fun_prop

theorem mem : solution f z ∈ feasible f := by
  intro b
  unfold solution axis
  split_ifs <;> constructor <;> first | positivity | simp_all

private theorem stationarity {b : Bool} (hb : f b = true) :
    solution f z b = 4 * max 0 (z b + r * (solution f z (!b) / 4)) := by
  cases h : f (!b)
  · simp [solution, hb, h]
  · simpa [solution, hb, h] using fixed (z b) (z (!b))

theorem kkt {b : Bool} (hb : f b = true) :
    gradient z (solution f z) b ≤ 0 ∧
    (0 < solution f z b → gradient z (solution f z) b = 0) := by
  have h := stationarity f z hb
  unfold gradient
  rcases le_total (z b + r * (solution f z (!b) / 4)) 0 with ht|ht
  · rw [max_eq_left ht] at h
    constructor
    · linarith
    · intro hp; linarith
  rw [max_eq_right ht] at h
  constructor
  · linarith
  · intro; linarith

private theorem orthogonal (b : Bool) :
    gradient z (solution f z) b * solution f z b = 0 := by
  rcases (mem f z b).1.eq_or_lt with h|h
  · rw [← h, mul_zero]
  have hb : f b = true := by
    cases he : f b
    · exact (h.ne' ((mem f z b).2 he)).elim
    · rfl
  rw [(kkt f z hb).2 h, zero_mul]

theorem gain : 2 * objective z (solution f z) = energy (solution f z) := by
  have hl := orthogonal f z false
  have hr := orthogonal f z true
  simp only [gradient, Bool.not_true, Bool.not_false] at hl hr
  unfold objective energy
  linear_combination 2 * hl + 2 * hr

private theorem polar {v : Pair} (hv : v ∈ feasible f) (b : Bool) :
    gradient z (solution f z) b * v b ≤ 0 := by
  cases h : f b
  · rw [(hv b).2 h, mul_zero]
  · exact mul_nonpos_of_nonpos_of_nonneg (kkt f z h).1 (hv b).1

/-- Uniform separation, including at scores on the boundaries between faces. -/
theorem gap {v : Pair} (hv : v ∈ feasible f) :
    (1 - r) / 8 * ((v false - solution f z false) ^ 2 +
      (v true - solution f z true) ^ 2) ≤ objective z (solution f z) - objective z v := by
  have hl := polar f z hv false
  have hr := polar f z hv true
  have h1 := orthogonal f z false
  have h2 := orthogonal f z true
  simp only [gradient, Bool.not_true, Bool.not_false] at hl hr h1 h2
  have hd := mul_nonneg bounds.1.le (sq_nonneg
    ((v false - solution f z false) - (v true - solution f z true)))
  unfold objective energy
  linear_combination hl + hr - h1 - h2 + hd / 8

theorem unique {v : Pair} (hv : v ∈ feasible f) :
    IsMaxOn (objective z) (feasible f) v ↔ v = solution f z := by
  have hc : 0 < (1 - r) / 8 := div_pos (sub_pos.mpr bounds.2) (by norm_num)
  constructor
  · intro h
    have he := (gap f z hv).trans (sub_nonpos.mpr (isMaxOn_iff.mp h _ (mem f z)))
    have hd := nonpos_of_mul_nonpos_right he hc
    funext b
    cases b <;> apply sub_eq_zero.mp <;> nlinarith [sq_nonneg (v false - solution f z false),
      sq_nonneg (v true - solution f z true)]
  rintro rfl
  refine isMaxOn_iff.mpr fun u hu ↦ sub_nonneg.mp (le_trans ?_ (gap f z hu))
  positivity

/-- Score for releasing a zero coordinate after optimizing the opposite one. -/
def signal (b : Bool) :=
  z b + r * (if f (!b) then max 0 (z (!b)) else 0)

theorem zero_iff {b : Bool} (hb : f b = true) :
    solution f z b = 0 ↔ signal f z b ≤ 0 := by
  have hr := bounds.1
  unfold solution signal axis
  cases h : f (!b)
  · simp [hb]
  simp only [hb, ite_true]
  rw [mul_eq_zero, max_eq_left_iff, max_le_iff, div_le_iff₀ det_pos, zero_mul]
  rw [mul_max_of_nonneg _ _ hr.le, mul_zero, add_max, add_zero, max_le_iff]
  norm_num

theorem uniform_iff : solution f z = 0 ↔ ∀ b, f b = true → z b ≤ 0 := by
  constructor
  · intro h b hb
    have ht := (kkt f z hb).1
    simpa [h, gradient] using ht
  intro h
  funext b
  cases hb : f b
  · exact (mem f z b).2 hb
  change solution f z b = 0
  apply (zero_iff f z hb).mpr
  unfold signal
  cases ht : f (!b)
  · simpa using h b hb
  · simpa [max_eq_left (h _ ht)] using h b hb

private theorem inactive {b : Bool} (h : solution f z b = 0) :
    gradient z (solution f z) b = signal f z b := by
  unfold gradient signal
  rw [h]
  cases ht : f (!b)
  · rw [(mem f z _).2 ht]
    simp
  rw [stationarity f z ht, Bool.not_not, h]
  simp
  ring

/-- A one-sided derivative bound suffices for exact selection off the switching lines. -/
theorem selection {b : Bool} {V Z : ℕ → Pair} {a : ℕ → ℝ}
    (hz : Tendsto Z atTop (𝓝 z)) (hv : Tendsto V atTop (𝓝 (solution f z)))
    (ha : Tendsto a atTop (𝓝 0)) (ht : signal f z b ≠ 0)
    (hf : ∀ᶠ n in atTop, V n ∈ feasible f)
    (hd : ∀ᶠ n in atTop, f b = true → 0 < V n b → 0 ≤ gradient (Z n) (V n) b + a n) :
    ∀ᶠ n in atTop, V n b = 0 ↔ solution f z b = 0 := by
  cases hb : f b
  · exact hf.mono fun _ hn ↦ iff_of_true ((hn b).2 hb) ((mem f z b).2 hb)
  rcases (mem f z b).1.eq_or_lt with h|h
  · have hn := ((zero_iff f z hb).mp h.symm).lt_of_ne ht
    have hg : Tendsto (fun n ↦ gradient (Z n) (V n) b + a n) atTop
        (𝓝 (gradient z (solution f z) b + 0)) := by
      unfold gradient
      exact ((tendsto_pi_nhds.mp hz b).sub (((tendsto_pi_nhds.mp hv b).sub
        ((tendsto_pi_nhds.mp hv (!b)).const_mul r)).div_const 4)).add ha
    rw [inactive f z h.symm, add_zero] at hg
    filter_upwards [hf, hd, hg.eventually (gt_mem_nhds hn)] with n h1 h2 h3
    exact iff_of_true (le_antisymm (le_of_not_gt fun hp ↦ h3.not_ge (h2 hb hp)) (h1 b).1) h.symm
  filter_upwards [(tendsto_pi_nhds.mp hv b).eventually (lt_mem_nhds h)] with n hn
  exact iff_of_false (ne_of_gt hn) h.ne'

/-- X and Y are inward endpoint movements capped by the sample spacings L and R.
G measures log likelihood gain over the uniform on the sample span.
B is the gain of an asymptotically optimal trial and A an upper - bound error. -/
theorem stability {Z V : ℕ → Pair} {L R X Y G A B : ℕ → ℝ} {l u : ℝ}
    (hz : Tendsto Z atTop (𝓝 z)) (hl : Tendsto L atTop (𝓝 l)) (hr : Tendsto R atTop (𝓝 u))
    (ha : Tendsto A atTop (𝓝 0)) (hb : Tendsto B atTop (𝓝 (objective z (solution f z))))
    (h : ∀ᶠ n in atTop, V n ∈ feasible f ∧ X n ≤ L n ∧ Y n ≤ R n ∧ B n ≤ G n ∧
      G n ≤ objective (Z n) (V n) - ((L n - X n) + (R n - Y n)) / 2 + A n) :
    Tendsto V atTop (𝓝 (solution f z)) ∧ Tendsto X atTop (𝓝 l) ∧
    Tendsto Y atTop (𝓝 u) ∧ Tendsto (fun n ↦ 2 * G n) atTop (𝓝 (energy (solution f z))) := by
  let U := fun n ↦ objective (Z n) (solution f (Z n)) + A n
  have hc : Continuous (fun t ↦ objective t (solution f t)) := by
    have := continuous_solution f
    unfold objective energy
    fun_prop
  have hu : Tendsto U atTop (𝓝 (objective z (solution f z))) := by
    simpa only [add_zero] using! (((hc.tendsto _).comp hz).add ha)
  have hg : Tendsto G atTop (𝓝 (objective z (solution f z))) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hb hu
      (h.mono fun _ hn ↦ hn.2.2.2.1) ?_
    filter_upwards [h] with n hn
    obtain ⟨hv, hx, hy, _, hg⟩ := hn
    have hm := (unique f (Z n) (mem f (Z n))).mpr rfl
    unfold U
    linarith [isMaxOn_iff.mp hm _ hv]
  have hd := hu.sub hg
  rw [sub_self] at hd
  let D := fun n b ↦ V n b - solution f (Z n) b
  have hk : 0 < (1 - r) / 8 := div_pos (sub_pos.mpr bounds.2) (by norm_num)
  obtain ⟨hs, hx, hy⟩ := pinch (V := fun n ↦ D n false ^ 2 + D n true ^ 2)
    (X := X) (Y := Y) hk hl hr hd (by
      filter_upwards [h] with n hn
      obtain ⟨hv, hx, hy, _, hg⟩ := hn
      refine ⟨by positivity, hx, hy, ?_⟩
      unfold D U
      linarith [gap f (Z n) hv])
  refine ⟨tendsto_pi_nhds.mpr fun b ↦ ?_, hx, hy, ?_⟩
  · have hb' : Tendsto (fun n ↦ D n b ^ 2) atTop (𝓝 0) := by
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hs
        (fun _ ↦ sq_nonneg _) ?_
      intro n
      cases b
      · exact le_add_of_nonneg_right (sq_nonneg _)
      · exact le_add_of_nonneg_left (sq_nonneg _)
    have ht : Tendsto (fun n ↦ D n b) atTop (𝓝 0) := by
      rw [tendsto_zero_iff_norm_tendsto_zero]
      simpa only [sqrt_sq_eq_abs, sqrt_zero, Real.norm_eq_abs] using hb'.sqrt
    have hv := tendsto_pi_nhds.mp (((continuous_solution f).tendsto _).comp hz) b
    simpa only [D, Function.comp_apply, sub_add_cancel, zero_add] using ht.add hv
  · rw [← gain]
    exact hg.const_mul 2


open Asymptotics.FKMLFractional

def freeDomain := domain ∩ holds none none (mask f false) (mask f true)

/-- Recover location and scale from physical endpoints and reciprocal shape deficits. -/
def chart (l u : ℝ) (c : Pair) : Chart :=
  let s := (u - l) / (2 + c false + c true)
  ((l + s * (1 + c false), s), (1 + c false)⁻¹, (1 + c true)⁻¹)

variable {f} {l u : ℝ} {c : Pair}

theorem chart_mem (hl : l < u) (hc : c ∈ feasible f) : chart l u c ∈ freeDomain f := by
  have h (b) : (1 + c b)⁻¹ ∈ Icc (-1 : ℝ) 1 ∩ allowed (mask f b) := by
    have hn := (hc b).1
    have hp : 0 < 1 + c b := by linarith
    refine ⟨⟨by linarith [inv_pos.mpr hp], inv_le_one_of_one_le₀ (by linarith)⟩, ?_⟩
    cases he : f b
    · simp [mask, he, (hc b).2 he, allowed]
    · simp [mask, he, allowed]
  have ha := (hc false).1
  have hb := (hc true).1
  exact ⟨⟨div_pos (sub_pos.mpr hl) (by linarith), (h false).1, (h true).1⟩,
    ⟨trivial, trivial⟩, (h false).2, (h true).2⟩

theorem chart_ends (hc : c ∈ feasible f) (l u : ℝ) :
    (chart l u c).1.1 - reach false (chart l u c) = l ∧
    (chart l u c).1.1 + reach true (chart l u c) = u := by
  have hd : 0 < 2 + c false + c true := by linarith [(hc false).1, (hc true).1]
  simp only [chart, reach, shape, Bool.false_eq_true, ite_false, ite_true, div_inv_eq_mul]
  constructor
  · ring
  · field_simp
    ring

private theorem edge {a s d : ℝ} (ha : 0 ≤ a) :
    side s (1 + a)⁻¹ d ↔ d < s / (1 + a)⁻¹ ∨ (d = s / (1 + a)⁻¹ ∧ a = 0) := by
  have hp : 0 < (1 + a)⁻¹ := by positivity
  simp [side, hp.not_ge]

theorem chart_density (hl : l < u) (hc : c ∈ feasible f) (x : ℝ) :
    0 < density x (chart l u c) ↔
      (l < x ∨ (l = x ∧ c false = 0)) ∧ (x < u ∨ (x = u ∧ c true = 0)) := by
  erw [density_pos_iff (chart_mem hl hc).1, edge (hc false).1, edge (hc true).1]
  obtain ⟨hL, hR⟩ := chart_ends hc l u
  change (chart l u c).1.1 - (chart l u c).1.2 / (1 + c false)⁻¹ = l at hL
  change (chart l u c).1.1 + (chart l u c).1.2 / (1 + c true)⁻¹ = u at hR
  constructor <;> rintro ⟨h1|⟨h1, h2⟩, h3|⟨h3, h4⟩⟩ <;> constructor <;>
    first | left; linarith | right; exact ⟨by linarith, by assumption⟩

def deficit (q : Chart) : Pair := fun b ↦ (shape b q)⁻¹ - 1

theorem recover {q : Chart} (hq : q ∈ freeDomain f) (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    deficit q ∈ feasible f ∧
    chart (q.1.1 - reach false q) (q.1.1 + reach true q) (deficit q) = q := by
  have hd (b : Bool) (x : ℝ) (hx : 0 < x) (ht : x ≤ 1) (hm : x ∈ allowed (mask f b)) :
      0 ≤ x⁻¹ - 1 ∧ (f b = false → x⁻¹ - 1 = 0) := by
    refine ⟨sub_nonneg.mpr (one_le_inv₀ hx |>.mpr ht), fun he ↦ ?_⟩
    simp [mask, he, allowed] at hm
    simp [hm]
  constructor
  · rintro (_|_)
    · exact hd false _ ha hq.1.2.1.2 hq.2.2.1
    · exact hd true _ hb hq.1.2.2.2 hq.2.2.2
  have hs : (q.1.1 + q.1.2 / q.2.2 - (q.1.1 - q.1.2 / q.2.1)) /
      (2 + (q.2.1⁻¹ - 1) + (q.2.2⁻¹ - 1)) = q.1.2 := by
    have h : 0 < 2 + (q.2.1⁻¹ - 1) + (q.2.2⁻¹ - 1) := by
      linarith [inv_pos.mpr ha, inv_pos.mpr hb]
    rw [div_eq_iff h.ne']
    field_simp
    ring
  simp only [chart, reach, deficit, shape, Bool.false_eq_true, ite_false, ite_true, hs,
    add_sub_cancel, inv_inv]
  ext <;> simp
  ring

open MeasureTheory

/-- A global fit exists and eventually lies in the physical chart for every shape mask. -/
theorem exists_fit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {m S : ℝ} (hs : 0 < S) (y : IIDSample P (Strong.law (param m S))) (f : Bool → Bool) :
    ∃ q : EstimatorSequence Ω Chart, ∀ᵐ w ∂P,
      (∀ n ≥ 3, q.estimate n w ∈ freeDomain f ∧
        IsMaxOn (extendedTotal y logE n w) (freeDomain f) (q.estimate n w)) ∧
      Tendsto (fun n ↦ q.estimate n w) atTop (𝓝 (param m S)) ∧
      ∀ᶠ n in atTop, let p := q.estimate n w
        deficit p ∈ feasible f ∧
        chart (p.1.1 - reach false p) (p.1.1 + reach true p) (deficit p) = p := by
  have ht : param m S ∈ holds none none (mask f false) (mask f true) := by
    refine ⟨⟨trivial, trivial⟩, ?_, ?_⟩ <;> unfold mask <;> split <;> simp [allowed, param]
  obtain ⟨q, hq⟩ := Strong.selection (Uniform.mem m hs) y (holds_closed _ _ _ _) ht
  refine ⟨q, ?_⟩
  filter_upwards [hq] with w hw
  refine ⟨hw.1, hw.2, ?_⟩
  have hp : 0 < (param m S).2.1 := zero_lt_one
  filter_upwards [eventually_ge_atTop 3, hw.2.snd_nhds.fst_nhds.eventually (lt_mem_nhds hp),
    hw.2.snd_nhds.snd_nhds.eventually (lt_mem_nhds hp)] with n hn ha hb
  exact recover (hw.1 n hn).1 ha hb

end Asymptotics.FKMLGlobal.Uniform.Cone
