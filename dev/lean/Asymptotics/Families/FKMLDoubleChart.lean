module

public import Asymptotics.Families.FKMLDoubleTight
public import Asymptotics.Families.FKMLGlobalBridge
import all Asymptotics.Confine.AffinityWindow
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Double-critical fixed shapes in physical coordinates

## Deviations
Issue #142. Data are in the global FKML left gap units, with true
location one and scale one half. Both shape flags are false.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory Asymptotics.FKMLFractional Asymptotics.FKMLJoint
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.Face Asymptotics.FKMLCritical
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)
variable {l b : Bool} {n : ℕ} {q : Chart} {e : V}

def fixedFlags (l b : Bool) : Free := ⟨l,b,false,false⟩

def physicalSet (l b : Bool) : Set Chart :=
  {q | q ∈ domain ∧ q.2 = (c,c) ∧ (l = false → q.1.1 = 1) ∧ (b = false → q.1.2 = c)}

theorem true_mem (l b : Bool) : trueParam c c ∈ physicalSet l b :=
  ⟨⟨half_mem.1,half_domain,half_domain⟩,rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩

def scaled (n : ℕ) (q : Chart) := criticalRate n • vec (toChart c c q).1

def trialChart (n : ℕ) (e : V) : Chart :=
  ((e 0/criticalRate n,e 1/criticalRate n),c,c)

theorem trial_scaled (hn : 1 < n) (hq : q ∈ physicalSet l b) :
    trialChart n (scaled n q) = toChart c c q := by
  simp [trialChart,scaled,vec,mul_div_cancel_left₀ _ (rate_pos hn).ne',toChart,hq.2.1]

theorem scaled_mem (n : ℕ) (hq : q ∈ physicalSet l b) :
    scaled n q ∈ ends (fixedFlags l b) := by
  apply Submodule.smul_mem
  rw [ends_iff]
  refine ⟨0,2*(q.1.1-1),2*q.1.2-1,?_,?_,by simp,by simp,?_,?_⟩
  · intro h
    simp [hq.2.2.1 h]
  · intro h
    rw [hq.2.2.2 h]
    norm_num
  all_goals simp [vec,toChart,hq.2.1]; ring

theorem physical_trial (he : e ∈ ends (fixedFlags l b))
    (hz : trialChart n e ∈ localSet c c) :
    fromChart c c (trialChart n e) ∈ physicalSet l b := by
  obtain ⟨x,a,d,ha,hd,hx,hy,hu,hv⟩ := (ends_iff _ _).mp he
  rw [hx rfl] at hu
  rw [hy rfl] at hv
  dsimp only at hu hv
  refine ⟨fromChart_mem hz,rfl,?_,?_⟩
  · intro h
    rw [ha h] at hu hv
    simp only [fromChart,spanUnits,trialChart,hu,hv]
    ring
  · intro h
    rw [hd h] at hu hv
    simp only [fromChart,spanUnits,trialChart,hu,hv]
    ring

theorem chart_mem (hq : q ∈ physicalSet l b) : toChart c c q ∈ localSet c c := by
  refine ⟨?_,?_,?_⟩
  · change q.2.1 ∈ Ioo (0:ℝ) 1
    rw [hq.2.1]
    exact half_mem
  · change q.2.2 ∈ Ioo (0:ℝ) 1
    rw [hq.2.1]
    exact half_mem
  · simp only [spanUnits,toChart,hq.2.1]
    linarith [hq.1.1]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw) {w : Ω}

def Supported (n : ℕ) (w : Ω) (e : V) := ∀ j < n,
  distance c c (s.obs j w) (trialChart n e) ∈ Ioo 0 (spanUnits c c (trialChart n e))

theorem supported_iff (hn : 1 < n) (he : e ∈ ends (fixedFlags l b)) :
    Supported s n w e ↔ e ∈ feasibleEnds s (fixedFlags l b) n w := by
  have hp := rate_pos hn
  have eq (j : ℕ) : distance c c (s.obs j w) (trialChart n e) ∈
      Ioo 0 (spanUnits c c (trialChart n e)) ↔
      0 < criticalRate n*(leftGaps s c c).obs j w + e 0 ∧
      0 < criticalRate n*(rightGaps s c c).obs j w + e 1 := by
    let p := inside (s.obs j w)
    have H := Gain.span_eq half_mem.1 half_mem.1 p 0 0
    norm_num [Gain.span] at H
    have pos (d x : ℝ) : 0 < criticalRate n*d+x ↔ 0 < d+x/criticalRate n := by
      have he : criticalRate n*d+x = criticalRate n*(d+x/criticalRate n) := by
        rw [mul_add,mul_div_cancel₀ _ hp.ne']
      rw [he,mul_pos_iff_of_pos_left hp]
    rw [pos,pos]
    change gap c c p + e 0/criticalRate n ∈ Ioo 0
      (1+c/c+e 0/criticalRate n+c/c*(e 1/criticalRate n)) ↔
      0 < gap c c p + e 0/criticalRate n ∧ 0 < gap c c (1-p) + e 1/criticalRate n
    rw [mem_Ioo,and_congr_right_iff]
    intro _
    constructor <;> intro h <;> linarith
  constructor
  · exact fun h ↦ ⟨he,fun j hj ↦ ((eq j).mp (h j hj)).1,fun j hj ↦ ((eq j).mp (h j hj)).2⟩
  exact fun h j hj ↦ (eq j).mpr ⟨h.2.1 j hj,h.2.2 j hj⟩

end Asymptotics.FKMLDouble
