module

public import Asymptotics.Families.FKMLTransitionDirections
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact inverse coordinates for held critical–fractional fits

Issue #142. Widths are relative to the corresponding true half-width.
-/

@[expose] public section
noncomputable section
open Set Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
abbrev Coordinates := (ℝ × ℝ) × V

def loc (t : ℝ) (p : Coordinates) :=
  1 + (p.1.2 + p.2 1/t - p.1.1 - 2*p.2 0)/(2*t+1)

def sigma (t : ℝ) (p : Coordinates) := (p.1.1 + loc t p)/2 + p.2 0

def base (t : ℝ) := vec (c,t)
def width (t : ℝ) (p : Coordinates) (i : Fin 2) := 2*sigma t p - p.2 i/base t i

def decode (t : ℝ) (p : Coordinates) : Chart :=
  ((loc t p,sigma t p),sigma t p / width t p 0,2*t*sigma t p / width t p 1)

def Regular (t : ℝ) (p : Coordinates) :=
  0 < sigma t p ∧ ∀ i, 2*base t i*sigma t p < width t p i

variable {t : ℝ} {f : Free} {p : Coordinates}

theorem decode_encode (ht : 0 < t) {q : Chart} (hs : 0 < q.1.2)
    (hl : 0 < q.2.1) (hr : 0 < q.2.2) : decode t (encode t q) = q := by
  have ha : loc t (encode t q) = q.1.1 := by
    simp [loc,encode,toChart,vec]; field_simp; ring
  have hb : sigma t (encode t q) = q.1.2 := by
    rw [sigma,ha]; simp [encode,toChart,vec]; field_simp; ring
  rw [decode,ha,hb,width,width,hb]
  refine Prod.ext rfl ?_
  apply Prod.ext <;> simp [encode,vec,base] <;> field_simp <;> ring_nf
  exact mul_inv_cancel₀ ht.ne'

theorem Regular.bounds (h : Regular t p) :
    sigma t p < width t p 0 ∧ 2*t*sigma t p < width t p 1 := by
  constructor
  · simpa [base,vec] using h.2 0
  simpa [base,vec] using h.2 1

theorem encode_decode (ht : 0 < t) (h : Regular t p) : encode t (decode t p) = p := by
  have hs := h.1
  have hl := hs.trans h.bounds.1
  have hr : 0 < width t p 1 := lt_trans (by positivity) h.bounds.2
  apply Prod.ext
  · apply Prod.ext <;> simp [encode,decode,toChart] <;> field_simp <;>
      simp [width,base,vec,sigma,loc] <;> field_simp <;> ring
  ext i
  fin_cases i <;> simp [encode,decode,vec] <;> field_simp <;>
    simp [width,base,vec] <;> field_simp; ring

theorem decode_mem (ht : 0 < t) (hp : p ∈ directions t f) (h : Regular t p) :
    decode t p ∈ holds t f := by
  obtain ⟨a,b,ha,hb,hx,hy,hu,hv⟩ := hp
  have hs := h.1
  have hd {x y : ℝ} (hx : 0 < x) (hy : x < y) : x/y ∈ Icc (-1:ℝ) 1 :=
    ⟨by linarith [div_pos hx (hx.trans hy)],((div_lt_one (hx.trans hy)).mpr hy).le⟩
  have he : loc t p = 1+a/2 := by rw [loc,hu,hv]; field_simp; ring
  refine ⟨⟨hs,hd hs h.bounds.1,hd (by positivity) h.bounds.2⟩,?_,?_,?_,?_⟩
  · intro e; change loc t p = 1; rw [he,ha e]; ring
  · intro e; change sigma t p = c; rw [sigma,he,hu,hb e]; ring
  · intro e; change sigma t p / width t p 0 = c
    rw [width,hx e,zero_div,sub_zero]; field_simp
  · intro e; change 2*t*sigma t p / width t p 1 = t
    rw [width,hy e,zero_div,sub_zero]; field_simp

theorem section_exists (ht : 0 < t) (hf : FKMLDouble.twoFree f) :
    ∃ L : (ℝ × ℝ) →L[ℝ] V, ∀ e, (e,L e) ∈ directions t f := by
  let A := (LinearMap.fst ℝ (ℝ × ℝ) V).comp (directions t f).subtype
  have hs : Function.Surjective A := by
    intro e
    obtain ⟨v,hv⟩ := full_ends ht hf e
    exact ⟨⟨(e,v),hv⟩,rfl⟩
  obtain ⟨B,hB⟩ := A.exists_rightInverse_of_surjective (LinearMap.range_eq_top.mpr hs)
  let C := (LinearMap.snd ℝ (ℝ × ℝ) V).comp ((directions t f).subtype.comp B)
  refine ⟨C.toContinuousLinearMap,fun e ↦ ?_⟩
  have he : (B e).val.1 = e := DFunLike.congr_fun hB e
  change (e,(B e).val.2) ∈ directions t f
  exact (show ((B e).val.1,(B e).val.2) ∈ directions t f from (B e).property) |>
    fun h ↦ by rwa [he] at h

end Asymptotics.FKMLTransition
