module

public import Asymptotics.Families.FKMLTransitionChart
public import Asymptotics.Families.FKMLTransitionFastControl
public import Asymptotics.Families.FKMLDoubleTrial
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform physical trials for the critical–fractional experiment

Issue #142. The endpoint corrections to the shape vector vanish at two
different speeds on the square-root scale.
-/

@[expose] public section
noncomputable section
open Set Filter Topology Real Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
abbrev Rates := (ℝ × ℝ) × ℝ
variable {t : ℝ} {f : Free} (ht : t ∈ Ioo c 1) (hf : FKMLDouble.twoFree f)

def rates (t : ℝ) (n : ℕ) : Rates := (FKMLDouble.rates n,√(n:ℝ)/(n:ℝ)^t)

theorem rates_zero (ht : t ∈ Ioo c 1) : Tendsto (rates t) atTop (𝓝 0) :=
  FKMLDouble.rates_zero.prodMk_nhds (root_ratio ht)

def liftShape := (section_exists (show 0 < t by linarith [ht.1]) hf).choose

def correction (r : Rates) (p : Coordinates) := (r.1.2*p.1.1,r.2*p.1.2)

def assemble (r : Rates) (p : Coordinates) :=
  r.1.1 • (correction r p,p.2 + liftShape ht hf (correction r p))

def trial (n : ℕ) (p : Coordinates) := decode t (assemble ht hf (rates t n) p)

theorem assemble_mem (r : Rates) {p : Coordinates} (hp : p.2 ∈ shapes t f) :
    assemble ht hf r p ∈ directions t f := by
  apply Submodule.smul_mem
  have h : (correction r p,liftShape ht hf (correction r p)) ∈ directions t f :=
    (section_exists (show 0 < t by linarith [ht.1]) hf).choose_spec _
  change (0,p.2) ∈ directions t f at hp
  simpa [Prod.mk_add_mk] using (directions t f).add_mem hp h

private def adjustedShift (r : Rates) (p : Coordinates) : V :=
  WithLp.toLp 2 fun i ↦ (p.2 + liftShape ht hf (correction r p)) i /
    width t (assemble ht hf r p) i

private theorem near (p : Coordinates) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ z : Rates × Coordinates in 𝓝 (0,p),
      Regular t (assemble ht hf z.1 z.2) ∧ ‖adjustedShift ht hf z.1 z.2 - z.2.2‖ < ε := by
  have ha : Continuous (fun z : Rates × Coordinates ↦ assemble ht hf z.1 z.2) := by
    unfold assemble correction; fun_prop
  have hb : Continuous (sigma t) := by unfold sigma loc; fun_prop
  have hw (i) : Continuous (fun z ↦ width t z i) := by unfold width sigma loc; fun_prop
  have h0 : assemble ht hf 0 p = 0 := by simp [assemble]
  have hs : sigma t (assemble ht hf 0 p) = c := by norm_num [h0,sigma,loc]
  have h1 (i) : width t (assemble ht hf 0 p) i = 1 := by norm_num [width,hs,h0,sigma,loc]
  have hx : ContinuousAt (fun z : Rates × Coordinates ↦ adjustedShift ht hf z.1 z.2) (0,p) := by
    unfold adjustedShift
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    dsimp only
    apply ContinuousAt.div
    · unfold correction; fun_prop
    · exact ((hw i).comp ha).continuousAt
    · simp [h1]
  have he : adjustedShift ht hf 0 p = p.2 := by
    ext i; simp [adjustedShift,h1,show correction 0 p = 0 by simp [correction]]
  have hu := (hx.sub continuousAt_snd.snd).norm.eventually
    (gt_mem_nhds (show ‖adjustedShift ht hf 0 p-p.2‖ < ε by simpa [he]))
  have hl : Tendsto (fun z ↦ sigma t (assemble ht hf z.1 z.2)) (𝓝 (0,p)) (𝓝 c) := by
    simpa only [Function.comp_def,hs] using (hb.comp ha).continuousAt (x := (0,p)) |>.tendsto
  have hm : ∀ᶠ z : Rates × Coordinates in 𝓝 (0,p), ∀ i,
      2*base t i*sigma t (assemble ht hf z.1 z.2) < width t (assemble ht hf z.1 z.2) i := by
    apply eventually_all.mpr
    intro i
    have h : Tendsto (fun z ↦ width t (assemble ht hf z.1 z.2) i) (𝓝 (0,p)) (𝓝 1) := by
      simpa only [Function.comp_def,h1] using ((hw i).comp ha).continuousAt (x := (0,p)) |>.tendsto
    exact (hl.const_mul (2*base t i)).eventually_lt h (by
      fin_cases i <;> norm_num [base,vec] ; linarith [ht.2])
  filter_upwards [hl.eventually (lt_mem_nhds (by norm_num : 0 < c)),hm,hu] with z h j k
  exact ⟨⟨h,j⟩,k⟩

theorem assemble_fst {n : ℕ} (hn : 0 < n) (p : Coordinates) :
    (assemble ht hf (rates t n) p).1 = (p.1.1/criticalRate n,p.1.2/(n:ℝ)^t) := by
  apply Prod.ext
  · simp only [assemble,rates,correction,FKMLDouble.rates,criticalRate,
      sqrt_mul (by positivity : 0 ≤ (n:ℝ)),Prod.smul_fst,smul_eq_mul,div_eq_inv_mul,mul_inv_rev]
    ring
  change (√(n:ℝ))⁻¹ * (√(n:ℝ)/(n:ℝ)^t * p.1.2) = _
  field_simp

private theorem shift_eq {n : ℕ} (hn : 0 < n) {p : Coordinates}
    (hz : Regular t (assemble ht hf (rates t n) p)) :
    shapeShift c t n (trial ht hf n p) = adjustedShift ht hf (rates t n) p := by
  let z := assemble ht hf (rates t n) p
  have ht0 : 0 < t := by linarith [ht.1]
  have hs : 0 < sigma t z := hz.1
  have h (i) : √(n:ℝ)*(2*base t i*sigma t z / width t z i-base t i) =
      (p.2+liftShape ht hf (correction (rates t n) p)) i / width t z i := by
    have hb : 0 < base t i := by fin_cases i <;> simp [base,vec,ht0]
    have hw : 0 < width t z i := lt_trans (by positivity) (hz.2 i)
    have he : √(n:ℝ)*z.2 i = (p.2+liftShape ht hf (correction (rates t n) p)) i := by
      change √(n:ℝ)*((√(n:ℝ))⁻¹*((p.2+liftShape ht hf (correction (rates t n) p)) i)) = _
      exact mul_inv_cancel_left₀ (by positivity) _
    rw [← he]
    field_simp
    unfold width
    field_simp
    ring
  ext i
  fin_cases i
  · simpa [shapeShift,trial,decode,vec,adjustedShift,base,z] using h 0
  simpa [shapeShift,trial,decode,vec,adjustedShift,base,z] using h 1

theorem trial_window (R : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ p : Coordinates, p.2 ∈ shapes t f → ‖p‖ ≤ R →
      Regular t (assemble ht hf (rates t n) p) ∧ trial ht hf n p ∈ holds t f ∧
      (toChart c t (trial ht hf n p)).1 = (p.1.1/criticalRate n,p.1.2/(n:ℝ)^t) ∧
      ‖shapeShift c t n (trial ht hf n p) - p.2‖ < ε := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h := (isCompact_closedBall (0 : Coordinates) R).eventually_forall_of_forall_eventually
    (P := fun r p ↦ Regular t (assemble ht hf r p) ∧ ‖adjustedShift ht hf r p - p.2‖ < ε)
    (fun p _ ↦ near ht hf p hε)
  filter_upwards [(rates_zero ht).eventually h,eventually_gt_atTop 0] with n hw hn p hp hb
  obtain ⟨hz,he⟩ := hw p (by simpa using hb)
  exact ⟨hz,decode_mem ht0 (assemble_mem ht hf _ hp) hz,
    (congrArg Prod.fst (encode_decode ht0 hz)).trans (assemble_fst ht hf hn p),
    by rw [shift_eq ht hf hn hz]; exact he⟩

end Asymptotics.FKMLTransition
