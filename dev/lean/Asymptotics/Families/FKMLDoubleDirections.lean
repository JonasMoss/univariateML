module

public import Asymptotics.Families.FKMLDoubleMLE
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact endpoint and shape coordinates with arbitrary FKML holds

## Deviations
Issue #142. Positive fitted shapes suffice. The linear section need
not be unique and contributes only at the faster endpoint rate.
-/

@[expose] public section
noncomputable section
open Set Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLDouble

local notation "c" => (1/2 : ℝ)

def heldSet (f : Free) : Set Chart :=
  {q | q ∈ domain ∧ (f.loc = false → q.1.1 = 1) ∧ (f.scale = false → q.1.2 = c) ∧
    (f.fast = false → q.2.1 = c) ∧ (f.slow = false → q.2.2 = c)}

def adjusted (q : Chart) := vec (q.1.2*(q.2.1-c)/q.2.1,q.1.2*(q.2.2-c)/q.2.2)

def encode (q : Chart) := (vec (toChart c c q).1,adjusted q)

def loc (p : V × V) := 1 + (p.1 1-p.1 0)/2 + p.2 1-p.2 0
def scale (p : V × V) := c + (p.1 0+p.1 1)/4 + (p.2 0+p.2 1)/2
def width (p : V × V) (i : Fin 2) := 2*(scale p-p.2 i)
def decode (p : V × V) : Chart :=
  ((loc p,scale p),scale p / width p 0,scale p / width p 1)

theorem encode_mem {q : Chart} {f : Free} (hq : q ∈ heldSet f)
    (hl : 0 < q.2.1) (hr : 0 < q.2.2) : encode q ∈ directions f := by
  obtain ⟨_,ha,hb,hx,hy⟩ := hq
  refine ⟨2*(q.1.1-1),2*q.1.2-1,fun h ↦ by simp [ha h],fun h ↦ by rw [hb h]; norm_num,
    fun h ↦ by simp [encode,adjusted,vec,hx h],fun h ↦ by simp [encode,adjusted,vec,hy h],?_,?_⟩
  all_goals simp [encode,adjusted,vec,toChart]; field_simp; ring

theorem decode_encode {q : Chart} (hs : 0 < q.1.2) (hl : 0 < q.2.1) (hr : 0 < q.2.2) :
    decode (encode q) = q := by
  have ha : loc (encode q) = q.1.1 := by
    simp [loc,encode,toChart,adjusted,vec]; field_simp; ring
  have hb : scale (encode q) = q.1.2 := by
    simp [scale,encode,toChart,adjusted,vec]; field_simp; ring
  have hx : width (encode q) 0 = q.1.2/q.2.1 := by
    rw [width,hb]; simp [encode,adjusted,vec]; field_simp; ring
  have hy : width (encode q) 1 = q.1.2/q.2.2 := by
    rw [width,hb]; simp [encode,adjusted,vec]; field_simp; ring
  rw [decode,ha,hb,hx,hy,div_div_cancel₀ hs.ne',div_div_cancel₀ hs.ne']

theorem encode_decode {p : V × V} (hs : 0 < scale p) (hw : ∀ i, 0 < width p i) :
    encode (decode p) = p := by
  have h₀ := hw 0
  have h₁ := hw 1
  apply Prod.ext <;> ext i <;> fin_cases i <;>
    simp [encode,decode,adjusted,vec,toChart] <;> field_simp <;>
    simp only [width,loc,scale] <;> ring

theorem decode_mem {p : V × V} {f : Free} (hp : p ∈ directions f)
    (hs : 0 < scale p) (hw : ∀ i, scale p < width p i) : decode p ∈ heldSet f := by
  obtain ⟨a,b,ha,hb,hx,hy,hu,hv⟩ := hp
  have h (i) : scale p / width p i ∈ Icc (-1:ℝ) 1 :=
    ⟨by linarith [div_pos hs (hs.trans (hw i))],(div_lt_one (hs.trans (hw i))).mpr (hw i) |>.le⟩
  refine ⟨⟨hs,h 0,h 1⟩,?_,?_,?_,?_⟩
  · intro h; change loc p = 1; unfold loc; linarith [ha h]
  · intro h; change scale p = c; unfold scale; linarith [hb h]
  · intro h; change scale p / width p 0 = c
    rw [width,hx h,sub_zero]; field_simp
  · intro h; change scale p / width p 1 = c
    rw [width,hy h,sub_zero]; field_simp

theorem section_exists (f : Free) :
    ∃ L : V →L[ℝ] V, ∀ e ∈ ends f, (e,L e) ∈ directions f := by
  let A : directions f →ₗ[ℝ] ends f :=
    (LinearMap.fst ℝ V V).restrict (fun p h ↦ (ends_iff f p.1).mpr ⟨p.2,h⟩)
  have hs : Function.Surjective A := by
    intro e
    obtain ⟨x,hx⟩ := (ends_iff f e).mp e.property
    exact ⟨⟨(e,x),hx⟩,rfl⟩
  obtain ⟨B,hB⟩ := A.exists_rightInverse_of_surjective (LinearMap.range_eq_top.mpr hs)
  let C := (LinearMap.snd ℝ V V).comp ((directions f).subtype.comp B)
  obtain ⟨L,hL⟩ := C.exists_extend
  refine ⟨L.toContinuousLinearMap,?_⟩
  intro e he
  let y : ends f := ⟨e,he⟩
  have h₁ : (B y).val.1 = e := congrArg Subtype.val (DFunLike.congr_fun hB y)
  have h₂ : L e = (B y).val.2 := DFunLike.congr_fun hL y
  change (e,L e) ∈ directions f
  rw [h₂,← h₁]
  exact (B y).property

def liftShape (f : Free) := (section_exists f).choose

theorem lift_mem (f : Free) {e : V} (he : e ∈ ends f) :
    (e,liftShape f e) ∈ directions f := (section_exists f).choose_spec e he

theorem split_iff (f : Free) (p : V × V) :
    p ∈ directions f ↔ p.1 ∈ ends f ∧ p.2 - liftShape f p.1 ∈ shapes f := by
  constructor
  · intro hp
    have he := (ends_iff f p.1).mpr ⟨p.2,hp⟩
    refine ⟨he,?_⟩
    change (0,p.2 - liftShape f p.1) ∈ directions f
    simpa only [Prod.mk_sub_mk,sub_self] using (directions f).sub_mem
      (show (p.1,p.2) ∈ directions f from hp) (lift_mem f he)
  rintro ⟨he,hx⟩
  change (0,p.2 - liftShape f p.1) ∈ directions f at hx
  simpa [Prod.mk_add_mk] using (directions f).add_mem hx (lift_mem f he)

end Asymptotics.FKMLDouble
