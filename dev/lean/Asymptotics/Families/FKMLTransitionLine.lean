module

public import Asymptotics.Families.FKMLTransitionFit
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Single-parameter lines in the transition chart, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1) {f : Free} (hf : FKMLDouble.twoFree f)
    {Q : ℕ → Ω → Chart}

inductive Single where
  | location | scale | fractional | critical

namespace Single
variable (k : Single)

def mask : Single → Free
  | location => ⟨true,false,false,false⟩
  | scale => ⟨false,true,false,false⟩
  | fractional => ⟨false,false,true,false⟩
  | critical => ⟨false,false,false,true⟩

def pair : Single → Free
  | location | scale => ⟨true,true,false,false⟩
  | fractional | critical => ⟨false,false,true,true⟩

theorem two : FKMLDouble.twoFree k.pair := by cases k <;> simp [pair,FKMLDouble.twoFree]

theorem subset : holds t k.mask ⊆ holds t k.pair := by
  cases k <;> simp [holds,mask,pair,subset_def] <;> tauto

include ht in
theorem zero_shape {v : V} (hv : v ∈ shapes t k.pair) : v = 0 := by
  change ((0,0),v) ∈ directions t k.pair at hv
  obtain ⟨a,b,ha,hb,hx,hy,hl,hr⟩ := hv
  have hz : v 0 = 0 ∧ v 1 = 0 := by
    cases k
    · exact ⟨hx rfl,hy rfl⟩
    · exact ⟨hx rfl,hy rfl⟩
    all_goals
      simp only [ha rfl,hb rfl,zero_sub,mul_zero,zero_add,sub_zero] at hl hr
      replace hl := neg_eq_zero.mp hl.symm
      replace hr := neg_eq_zero.mp hr.symm
      exact ⟨(div_eq_zero_iff.mp hl).resolve_right (by norm_num),
        (div_eq_zero_iff.mp hr).resolve_right (by linarith [ht.1])⟩
  ext i
  fin_cases i
  · exact hz.1
  exact hz.2

def slope (t : ℝ) : Single → ℝ
  | location => -c/t
  | scale => 1
  | fractional | critical => 0

def slow : Single → Bool
  | critical => true
  | _ => false

def linked (t : ℝ) (e : ℝ × ℝ) : Prop :=
  if k.slow then e.2 = 0 else e.1 = slope t k * e.2

include ht in
theorem on_line {q : Chart} (hp : q ∈ holds t k.pair) (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    q ∈ holds t k.mask ↔ k.linked t (toChart c t q).1 := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨hd,hl,hs,hf,hg⟩ := hp
  cases k <;> simp [pair] at hl hs hf hg <;>
    simp [holds,mask,linked,slow,slope,toChart,ht0.ne', *] <;>
    field_simp <;> constructor <;> intro h <;> nlinarith

def coef (t : ℝ) (n : ℕ) := criticalRate n / (n:ℝ)^t * slope t k

def point (t : ℝ) (n : ℕ) (x : ℝ) : Coordinates :=
  if k.slow then ((x,0),0) else ((k.coef t n * x,x),0)

def active (e : ℝ × ℝ) := if k.slow then e.1 else e.2

theorem linked_point {n : ℕ} (hn : 1 < n) (x : ℝ) :
    k.linked t (fixedChart t n (k.point t n x)).1 := by
  have h := (FKMLDouble.rate_pos hn).ne'
  unfold linked fixedChart point coef
  split <;> simp_all; field_simp

theorem recover {n : ℕ} (hn : 1 < n) (p : Coordinates) (hp : p.2 = 0)
    (he : k.linked t (fixedChart t n p).1) :
    k.point t n (k.active p.1) = p := by
  have h := FKMLDouble.rate_pos hn
  unfold linked fixedChart at he
  unfold point active coef
  split at he <;> rename_i H
  · have hu : p.1.2 = 0 := (div_eq_zero_iff.mp he).resolve_right (by positivity)
    simp [H,Prod.ext_iff,hu,hp]
  have hu := (div_eq_iff h.ne').mp he
  simp only [H,Bool.false_eq_true,↓reduceIte,Prod.ext_iff,hp]
  simp [hu]; ring

include ht in
theorem coef_zero : Tendsto (k.coef t) atTop (𝓝 0) := by
  have h := ((isLittleO_log_rpow_atTop (show 0 < 2*t-1 by linarith [ht.1])).tendsto_div_nhds_zero.comp
    (tendsto_natCast_atTop_atTop (R:=ℝ))).sqrt
  rw [sqrt_zero] at h
  unfold coef
  simpa only [zero_mul] using (show Tendsto (fun n : ℕ ↦ criticalRate n / (n:ℝ)^t) atTop (𝓝 0) by
    apply h.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    have hn' : 0 < (n:ℝ) := by positivity
    simp only [Function.comp_apply,criticalRate,rpow_sub hn',rpow_one,two_mul,rpow_add hn']
    rw [div_div_eq_mul_div,mul_comm (log _),sqrt_div (by positivity),← sq,sqrt_sq (by positivity)]
    ).mul_const (slope t k)

end Single
end Asymptotics.FKMLTransition
