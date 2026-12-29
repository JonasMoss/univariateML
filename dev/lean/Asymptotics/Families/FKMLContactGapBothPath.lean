module

public import Asymptotics.Families.FKMLContactGapProfile
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-! # Opposite endpoint derivative with both FKML shapes free, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def farShape (t e H a σ : ℝ) := t*σ/(1+H-t*(e+σ/a-1))

def bothChart (t e H a σ : ℝ) : Chart := ((e+σ/a,σ),a,farShape t e H a σ)

variable {t e H a σ x : ℝ}

private theorem far_deriv {p : ℝ} (hs : 0 < σ)
    (hb : 0 < farShape t e H a σ) (hp : p ∈ Ioo (0:ℝ) 1)
    (hx : physical (bothChart t e H a σ) p = x) :
    let b := farShape t e H a σ
    HasDerivAt (fun y ↦ log (density x (bothChart t e y a σ)))
      ((-b*leftScore b a (1-p))/(t*σ/b)) H := by
  intro b
  let q := bothChart t e H a σ
  let k : ScoreSpace := WithLp.toLp 2 ![0,0,0,1]
  let d := fun y ↦ (farShape t e y a σ-b) • k
  have hne : 1+H-t*(e+σ/a-1) ≠ 0 := by
    intro h
    simp [farShape,h] at hb
  have h : HasDerivAt (fun y ↦ farShape t e y a σ) (-b/(t*σ/b)) H := by
    have hd := (hasDerivAt_const H (t*σ)).div
      (((hasDerivAt_id' H).const_add 1).sub_const (t*(e+σ/a-1))) hne
    convert hd using 1 <;> try rfl
    unfold b farShape
    field_simp
    ring
  have hd : HasDerivAt d ((-b/(t*σ/b)) • k) H := (h.sub_const b).smul_const k
  have hv := (logAt_analytic (q:=q) hs hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    H hd (by simp [d,b])
  rw [logAt_fderiv (q:=q) hs hp,vector_inner] at hv
  have hv' : HasDerivAt (logAt q p ∘ d) ((-b*leftScore b a (1-p))/(t*σ/b)) H := by
    rw [← div_mul_eq_mul_div]
    simpa [k,q,b,bothChart,fullScore,projection,rightScore] using hv
  apply hv'.congr_of_eventuallyEq
  filter_upwards with y
  rw [Function.comp_apply,logAt,show physical q p = x from hx]
  simp [move,q,d,k,b,bothChart]

theorem both_deriv (ht : t ∈ Ioo (0:ℝ) 1) (ha : a ∈ Ioc (0:ℝ) 1)
    (hs : 0 < σ) (hb : farShape t e H a σ ∈ Ioo (0:ℝ) 1) (he : e < x)
    (hx : t*(x-1)<1+H) :
    let b := farShape t e H a σ
    ∃ u ∈ Ioo (0:ℝ) 1, 0 < density x (bothChart t e H a σ) ∧
      t*σ/b * gap b a u = 1+H-t*(x-1) ∧
      HasDerivAt (fun y ↦ log (density x (bothChart t e y a σ)))
        ((-b*leftScore b a u)/(t*σ/b)) H := by
  intro b
  let q := bothChart t e H a σ
  have ht₀ := ht.1
  have hb₀ : 0 < b := hb.1
  have hq : q ∈ domain := ⟨hs,⟨by change -1 ≤ a; linarith [ha.1],ha.2⟩,
    ⟨by change -1 ≤ b; linarith,hb.2.le⟩⟩
  have hid : t*σ/b = 1+H-t*(e+σ/a-1) := by
    unfold b farShape
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ (mul_pos ht₀ hs).ne']
  have hl : q.1.1-x < q.1.2/q.2.1 := by change e+σ/a-x < σ/a; linarith
  have hr : x-q.1.1 < q.1.2/q.2.2 := by
    change x-(e+σ/a) < σ/b
    apply lt_of_mul_lt_mul_left _ ht₀.le
    rw [← mul_div_assoc,hid]
    linarith
  obtain ⟨p,hp,hp'⟩ := interior_witness hq (Or.inr hl) (Or.inr hr)
  refine ⟨1-p,⟨sub_pos.mpr hp.2,sub_lt_self _ hp.1⟩,?_,?_,far_deriv hs hb₀ hp hp'⟩
  · rw [← hp',density_on hq hp]
    exact weight_pos hq hp
  change e+σ/a+σ*(tail b (1-p)-tail a p) = x at hp'
  rw [show tail b (1-p) = (1-(1-p)^b)/b by rw [tail,ite_eq_right hb₀.ne']] at hp'
  change t*σ/b*((1-p)^b+b*tail a (1-(1-p))) = _
  rw [sub_sub_cancel,← hp']
  rw [show 1+H = t*σ/b + t*(e+σ/a-1) by linarith only [hid]]
  field_simp
  ring

end Asymptotics.FKMLContact
