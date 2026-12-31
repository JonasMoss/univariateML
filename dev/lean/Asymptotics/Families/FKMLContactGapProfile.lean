module

public import Asymptotics.Families.FKMLContactGapTrialFree
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML profile derivative with a fixed lower endpoint, issue #142

The likelihood in the local chart is analytic at interior observations
even when the left shape equals one. Only the scale must stay positive
to represent the path by a local chart offset.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact

def path (L : Bool) (t e H : ℝ) : Chart :=
  let μ := if L then 1+H/t else 1
  let σ := if L then 1 else 1+H
  ((μ,σ),σ/(μ-e),t)

variable {L : Bool} {t e H x : ℝ}

private theorem profile_deriv {μ σ a : ℝ → ℝ} {r s b p : ℝ}
    (hμ : HasDerivAt μ r H) (hσ : HasDerivAt σ s H) (ha : HasDerivAt a b H)
    (hs : 0 < σ H) (hp : p ∈ Ioo (0:ℝ) 1)
    (hx : physical ((μ H,σ H),a H,t) p = x) :
    HasDerivAt (fun h ↦ log (density x ((μ h,σ h),a h,t)))
      (r/σ H * locationScore (a H) t p + s/σ H * scaleScore (a H) t p +
        b*leftScore (a H) t p) H := by
  let q : Chart := ((μ H,σ H),a H,t)
  let i : ScoreSpace := WithLp.toLp 2 ![1,0,0,0]
  let j : ScoreSpace := WithLp.toLp 2 ![0,1,0,0]
  let k : ScoreSpace := WithLp.toLp 2 ![0,0,1,0]
  let d := fun h ↦ ((μ h-μ H)/σ H) • i + log (σ h/σ H) • j + (a h-a H) • k
  have hl := (hσ.div_const (σ H)).log (div_pos hs hs).ne'
  rw [div_self hs.ne',div_one] at hl
  have hd : HasDerivAt d ((r/σ H) • i + (s/σ H) • j + b • k) H :=
    ((((hμ.sub_const (μ H)).div_const (σ H)).smul_const i).add
      (hl.smul_const j)).add ((ha.sub_const (a H)).smul_const k)
  have hv := (logAt_analytic (q:=q) hs hp).differentiableAt.hasFDerivAt.comp_hasDerivAt_of_eq
    H hd (by simp [d,hs.ne'])
  rw [logAt_fderiv (q:=q) hs hp,vector_inner] at hv
  have hv' : HasDerivAt (logAt q p ∘ d)
      (r/σ H * locationScore (a H) t p + s/σ H * scaleScore (a H) t p +
        b*leftScore (a H) t p) H := by
    simpa [i,j,k,q,fullScore,projection] using hv
  apply hv'.congr_of_eventuallyEq
  filter_upwards [hσ.continuousAt.eventually (lt_mem_nhds hs)] with h hh
  rw [Function.comp_apply,logAt,show physical q p = x from hx]
  simp [move,q,d,i,j,k,exp_log (div_pos hh hs),mul_div_cancel₀ _ hs.ne']

theorem path_deriv (ht : t ∈ Ioo (0:ℝ) 1) (hq : path L t e H ∈ domain)
    (ha : 0 < (path L t e H).2.1) (he : e < x) (hx : t*(x-1)<1+H) :
    let q := path L t e H
    ∃ p ∈ Ioo (0:ℝ) 1, physical q p = x ∧ 0 < density x q ∧
      HasDerivAt (fun h ↦ log (density x (path L t e h)))
        ((if L then (locationScore q.2.1 t p-q.2.1^2*leftScore q.2.1 t p)/t
          else scaleScore q.2.1 t p+q.2.1*leftScore q.2.1 t p)/q.1.2) H := by
  intro q
  have ht₀ := ht.1
  have hs : 0 < q.1.2 := hq.1
  have hd : 0 < q.1.1-e := by
    change 0 < q.1.2/(q.1.1-e) at ha
    by_contra! hne
    exact ha.not_ge (div_nonpos_of_nonneg_of_nonpos hs.le hne)
  have hl : q.1.1-x < q.1.2/q.2.1 := by
    change q.1.1-x < q.1.2/(q.1.2/(q.1.1-e))
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
    linarith
  have hr : x-q.1.1 < q.1.2/q.2.2 := by
    cases L <;> simp only [q,path,Bool.false_eq_true,↓reduceIte]
    · rw [lt_div_iff₀ ht₀];linarith
    · rw [sub_add_eq_sub_sub,sub_lt_iff_lt_add,← add_div,lt_div_iff₀ ht₀];linarith
  obtain ⟨p,hp,hp'⟩ := interior_witness hq (Or.inr hl) (Or.inr hr)
  refine ⟨p,hp,hp',?_,?_⟩
  · rw [← hp',density_on hq hp]
    exact weight_pos hq hp
  cases L
  · have hμ := hasDerivAt_const H (1:ℝ)
    have hσ := (hasDerivAt_id' H).const_add 1
    have ha' := hσ.div (hμ.sub_const e) hd.ne'
    have h := profile_deriv (t:=t) hμ hσ ha' hs hp hp'
    convert h using 1 <;> try rfl
    simp only [Pi.div_apply,q,path,Bool.false_eq_true,↓reduceIte]
    change 0 < 1+H at hs
    change 0 < 1-e at hd
    field_simp
    ring
  · have hμ := ((hasDerivAt_id' H).div_const t).const_add 1
    have hσ := hasDerivAt_const H (1:ℝ)
    have ha' := hσ.div (hμ.sub_const e) hd.ne'
    have h := profile_deriv (t:=t) hμ hσ ha' hs hp hp'
    convert h using 1 <;> try rfl
    simp only [Pi.div_apply,q,path,↓reduceIte]
    change 0 < 1+H/t-e at hd
    field_simp
    ring

end Asymptotics.FKMLContact
