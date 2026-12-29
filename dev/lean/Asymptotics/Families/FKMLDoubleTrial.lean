module

public import Asymptotics.Families.FKMLDoubleDirections
public import Asymptotics.Families.FKMLJointTaylor
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Simultaneous double-critical trials

## Deviations
Issue #142. The two rate parameters are inverse square roots of n and
log n. The physical shape shift is approximated uniformly on bounded sets.
-/

@[expose] public section
noncomputable section
open Set Filter Topology Real Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable (f : Free)

def rates (n : ℕ) : ℝ × ℝ := ((√(n:ℝ))⁻¹,(√(log (n:ℝ)))⁻¹)

theorem rates_zero : Tendsto rates atTop (𝓝 0) := by
  have h := tendsto_natCast_atTop_atTop (R := ℝ)
  exact (tendsto_sqrt_atTop.comp h).inv_tendsto_atTop.prodMk_nhds
    (tendsto_sqrt_atTop.comp (tendsto_log_atTop.comp h)).inv_tendsto_atTop

def assemble (r : ℝ × ℝ) (p : V × V) :=
  r.1 • (r.2 • p.1,p.2 + r.2 • liftShape f p.1)

def trial (n : ℕ) (p : V × V) := decode (assemble f (rates n) p)

def admissible := (ends f : Set V) ×ˢ (shapes f : Set V)

theorem assemble_mem (r : ℝ × ℝ) {p : V × V} (hp : p ∈ admissible f) :
    assemble f r p ∈ directions f := by
  apply Submodule.smul_mem
  rw [split_iff]
  simp only [map_smul,add_sub_cancel_right]
  exact ⟨(ends f).smul_mem _ hp.1,hp.2⟩

def Regular (z : V × V) : Prop := 0 < scale z ∧ ∀ i, scale z < width z i

private def adjustedShift (r : ℝ × ℝ) (p : V × V) : V :=
  WithLp.toLp 2 fun i ↦ (p.2 + r.2 • liftShape f p.1) i / width (assemble f r p) i

private theorem near (p : V × V) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ z : (ℝ × ℝ) × (V × V) in 𝓝 (0,p),
      Regular (assemble f z.1 z.2) ∧ ‖adjustedShift f z.1 z.2 - z.2.2‖ < ε := by
  have ha : Continuous (fun z : (ℝ × ℝ) × (V × V) ↦ assemble f z.1 z.2) := by
    unfold assemble; fun_prop
  have hb : Continuous scale := by unfold scale; fun_prop
  have hw (i) : Continuous (fun z ↦ width z i) := by unfold width; fun_prop
  have h0 : assemble f 0 p = 0 := by simp [assemble]
  have h1 (i) : width (assemble f 0 p) i = 1 := by norm_num [h0,width,scale]
  have hs : scale (assemble f 0 p) = c := by simp [h0,scale]
  have hx : ContinuousAt (fun z : (ℝ × ℝ) × (V × V) ↦ adjustedShift f z.1 z.2) (0,p) := by
    unfold adjustedShift
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    dsimp only
    apply ContinuousAt.div
    · fun_prop
    · unfold width scale assemble; fun_prop
    · simp [h1]
  have he : adjustedShift f 0 p = p.2 := by ext i; simp [adjustedShift,h1]
  have hu := (hx.sub continuousAt_snd.snd).norm.eventually
    (gt_mem_nhds (show ‖adjustedShift f 0 p-p.2‖ < ε by simpa [he]))
  have ht : Tendsto (fun z ↦ scale (assemble f z.1 z.2)) (𝓝 (0,p)) (𝓝 c) := by
    simpa only [Function.comp_def,hs] using (hb.comp ha).continuousAt (x := (0,p)) |>.tendsto
  have hm : ∀ᶠ z : (ℝ × ℝ) × (V × V) in 𝓝 (0,p), ∀ i,
      scale (assemble f z.1 z.2) < width (assemble f z.1 z.2) i := by
    apply eventually_all.mpr
    intro i
    have h : Tendsto (fun z ↦ width (assemble f z.1 z.2) i) (𝓝 (0,p)) (𝓝 1) := by
      simpa only [Function.comp_def,h1] using ((hw i).comp ha).continuousAt (x := (0,p)) |>.tendsto
    exact ht.eventually_lt h (by norm_num)
  filter_upwards [ht.eventually (lt_mem_nhds (by norm_num : 0 < c)),hm,hu] with z h j k
  exact ⟨⟨h,j⟩,k⟩

theorem assemble_fst (n : ℕ) (p : V × V) :
    (assemble f (rates n) p).1 = (criticalRate n)⁻¹ • p.1 := by
  simp only [assemble,rates,criticalRate,sqrt_mul (by positivity : 0 ≤ (n:ℝ)),Prod.smul_fst,smul_smul,
    mul_inv_rev,mul_comm]

theorem trial_ends {n : ℕ} {p : V × V} (hz : Regular (assemble f (rates n) p)) :
    (toChart c c (trial f n p)).1 = (trialChart n p.1).1 := by
  have he := congrArg Prod.fst (encode_decode hz.1 (fun i ↦ hz.1.trans (hz.2 i)))
  rw [assemble_fst] at he
  have h (i : Fin 2) := congrArg (fun v : V ↦ v i) he
  exact Prod.ext (by simpa [encode,vec,trial,trialChart,div_eq_inv_mul] using h 0)
    (by simpa [encode,vec,trial,trialChart,div_eq_inv_mul] using h 1)

private theorem shift_eq {n : ℕ} (hn : 0 < n) {p : V × V}
    (hz : Regular (assemble f (rates n) p)) :
    shapeShift c c n (trial f n p) = adjustedShift f (rates n) p := by
  let z := assemble f (rates n) p
  have h (i) : √(n:ℝ)*(scale z / width z i-c) =
      (p.2+(rates n).2 • liftShape f p.1) i / width z i := by
    have hw : 0 < width z i := hz.1.trans (hz.2 i)
    have he : √(n:ℝ)*z.2 i = (p.2+(rates n).2 • liftShape f p.1) i := by
      change √(n:ℝ)*((√(n:ℝ))⁻¹*((p.2+(rates n).2 • liftShape f p.1) i)) = _
      exact mul_inv_cancel_left₀ (by positivity) _
    rw [← he]
    field_simp
    unfold width
    ring
  ext i
  fin_cases i <;> simp only [shapeShift,trial,decode,vec,adjustedShift,PiLp.smul_apply,
    smul_eq_mul,WithLp.ofLp_toLp,Prod.fst_sub,Prod.snd_sub] <;> exact h _

theorem trial_window (R : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ p ∈ admissible f, ‖p‖ ≤ R →
      Regular (assemble f (rates n) p) ∧ trial f n p ∈ heldSet f ∧
      (toChart c c (trial f n p)).1 = (trialChart n p.1).1 ∧
      ‖shapeShift c c n (trial f n p) - p.2‖ < ε := by
  have h := (isCompact_closedBall (0 : V × V) R).eventually_forall_of_forall_eventually
    (P := fun r p ↦ Regular (assemble f r p) ∧ ‖adjustedShift f r p - p.2‖ < ε)
    (fun p _ ↦ near f p hε)
  filter_upwards [rates_zero.eventually h,eventually_gt_atTop 0] with n hw hn p hp hb
  obtain ⟨hz,he⟩ := hw p (by simpa using hb)
  exact ⟨hz,decode_mem (assemble_mem f _ hp) hz.1 hz.2,trial_ends f hz,
    by rw [shift_eq f hn hz]; exact he⟩

end Asymptotics.FKMLDouble
