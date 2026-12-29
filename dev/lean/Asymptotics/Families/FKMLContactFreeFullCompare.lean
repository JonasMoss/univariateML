module

public import Asymptotics.Families.FKMLContactFreeFullFit
public import Asymptotics.Families.FKMLContactLeftBothArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparison in local FKML shape coordinates, issue #142

The segment between the scaled fit and the projected Gaussian score
stays in the trial neighborhood. In these coordinates the gradient
is the sum of the shape scores divided by the local rate.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {t d r a b h η R ε : ℝ} {x u : Pair}

private theorem segment_bounds (ht : t ∈ Ico (1/2:ℝ) 1) (hr : 0 < r)
    (hd : d ≤ 1/4) (hd' : d ≤ (1-t)/2) (hx : x.1 ≤ 0) (hu : u.1 ≤ 0)
    (hx' : ‖x‖ ≤ d*r) (hu' : ‖u‖ ≤ d*r) (hh : h ∈ Icc (0:ℝ) (1/2)) :
    let y := x+h • (u-x)
    1+y.1/r ∈ Ioc (0:ℝ) 1 ∧ t+y.2/r ∈ Ioo (0:ℝ) 1 ∧
      |1+y.1/r-1| ≤ d ∧ |t+y.2/r-t| ≤ d := by
  intro y
  have hh1 : 0 ≤ 1-h := by linarith [hh.2]
  have hy : ‖y‖ ≤ d*r := by
    rw [show y = (1-h) • x+h • u by unfold y; rw [sub_smul,one_smul,smul_sub]; abel]
    apply (norm_add_le _ _).trans
    rw [norm_smul,norm_smul,norm_eq_abs,norm_eq_abs,abs_of_nonneg hh1,abs_of_nonneg hh.1]
    linarith only [mul_le_mul_of_nonneg_left hx' hh1,mul_le_mul_of_nonneg_left hu' hh.1]
  have hfst : y.1 ≤ 0 := by
    change x.1+h*(u.1-x.1) ≤ 0
    linarith only [mul_nonpos_of_nonneg_of_nonpos hh1 hx,mul_nonpos_of_nonneg_of_nonpos hh.1 hu]
  have h₁ : |y.1/r| ≤ d := by
    rw [abs_div,abs_of_pos hr,div_le_iff₀ hr]
    exact (norm_fst_le _).trans hy
  have h₂ : |y.2/r| ≤ d := by
    rw [abs_div,abs_of_pos hr,div_le_iff₀ hr]
    exact (norm_snd_le _).trans hy
  rw [add_sub_cancel_left,add_sub_cancel_left]
  exact ⟨⟨by linarith [(abs_le.mp h₁).1],
    add_le_of_nonpos_right (div_nonpos_of_nonpos_of_nonneg hfst hr.le)⟩,
    ⟨by linarith [ht.1,(abs_le.mp h₂).1],by linarith [ht.2,(abs_le.mp h₂).2]⟩,h₁,h₂⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {n : ℕ} {w : Ω} {Y : ℝ}

private theorem local_deriv (ht : 0 < t) (hn : 0 < n)
    (hp : ∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) (hY : openAt s t n w Y)
    (v : Pair) (hr : 0 < r) (ha : 0 < 1+(x+h • v).1/r) (hb : 0 < t+(x+h • v).2/r) :
    HasDerivAt (fun y : ℝ ↦ fullTotal s t n w Y (1+(x+y • v).1/r) (t+(x+y • v).2/r))
      (project v (r⁻¹ • jointSum s t n w Y (1+(x+h • v).1/r) (t+(x+h • v).2/r))) h := by
  have he (z c d : ℝ) : z+(c+h*d)/r = z+c/r+h*(d/r) := by ring
  have ha' : 0 < 1+x.1/r+h*(v.1/r) := by rw [← he]; exact ha
  have hb' : 0 < t+x.2/r+h*(v.2/r) := by rw [← he]; exact hb
  have hg := full_curve_deriv s ht hn hp hY (a:=1+x.1/r) (b:=t+x.2/r)
    (v.1/r,v.2/r) h ha' hb'
  convert hg using 1
  · funext y
    simp only [Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
    congr 1 <;> ring
  simp only [Prod.fst_add,Prod.snd_add,Prod.smul_fst,Prod.smul_snd,smul_eq_mul,he,project]
  field_simp

theorem full_comparison (ht : t ∈ Ico (1/2:ℝ) 1) (hR : 0 < R) (hε : 0 < ε) :
    ∃ η > (0:ℝ), ∀ {n : ℕ} {w : Ω} {Y a b r d : ℝ} {Z : Pair},
      0 < n → (∀ j, s.obs j w ∈ Ioo (0:ℝ) 1) → openAt s t n w Y → 0 < r →
      d ≤ 1/4 → d ≤ (1-t)/2 → R ≤ d*r → ‖Both.projectShape t Z‖ ≤ R →
      marginCost n ≤ η → a ≤ 1 → 1-a ≤ d → |b-t| ≤ d →
      (∀ x ∈ Ioc (0:ℝ) 1, ∀ y ∈ Ioo (0:ℝ) 1,
        fullTotal s t n w Y x y ≤ fullTotal s t n w Y a b + marginCost n) →
      (∀ x y : ℝ, |x-1| ≤ d → |y-t| ≤ d → x ≤ 1 →
        let z := (r*(x-1),r*(y-t))
        ‖r⁻¹ • jointSum s t n w Y x y - (Z-Both.fisher t z)‖ ≤ η*(1+‖z‖)) →
      ‖(r*(a-1),r*(b-t))-Both.projectShape t Z‖ < ε := by
  obtain ⟨η,hη,harg⟩ := Both.shape_argmax ht hR hε
  refine ⟨η,hη,?_⟩
  intro n w Y a b r d Z hn hp ho hr hd hd' hR' hu hcost ha ha' hb hmax hg
  let x := (r*(a-1),r*(b-t))
  let u := Both.projectShape t Z
  let F := fun z : Pair ↦ fullTotal s t n w Y (1+z.1/r) (t+z.2/r)
  let G := fun z : Pair ↦ r⁻¹ • jointSum s t n w Y (1+z.1/r) (t+z.2/r)
  have hx : x.1 ≤ 0 := mul_nonpos_of_nonneg_of_nonpos hr.le (sub_nonpos.mpr ha)
  have hx' : ‖x‖ ≤ d*r := by
    simp only [x,Prod.norm_def,max_le_iff,norm_eq_abs,abs_mul,abs_of_pos hr,
      abs_of_nonpos (sub_nonpos.mpr ha),neg_sub,mul_comm d]
    exact ⟨mul_le_mul_of_nonneg_left ha' hr.le,mul_le_mul_of_nonneg_left hb hr.le⟩
  have hy := fun h hh ↦ segment_bounds (h:=h) ht hr hd hd' hx (Both.projectShape_fst t Z)
    hx' (hu.trans hR') hh
  refine harg (F:=F) (G:=G) hu hcost hx ?_ ?_ ?_
  · obtain ⟨h₁,h₂,_⟩ := hy (1/2) ⟨by norm_num,le_rfl⟩
    have he : F x = fullTotal s t n w Y a b := by simp [F,x,mul_div_cancel_left₀ _ hr.ne']
    rw [he]
    exact hmax _ h₁ _ h₂
  · intro h hh
    obtain ⟨h₁,h₂,_⟩ := hy h hh
    exact local_deriv s (x:=x) (h:=h) (by linarith [ht.1] : 0 < t) hn hp ho (u-x) hr h₁.1 h₂.1
  intro h hh
  obtain ⟨h₁,_,h₃,h₄⟩ := hy h hh
  have hg' := hg _ _ h₃ h₄ h₁.2
  simpa only [add_sub_cancel_left,mul_div_cancel₀ _ hr.ne',Prod.mk.eta] using hg'

end Asymptotics.FKMLContact
