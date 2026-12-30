module

public import Asymptotics.Families.FKMLContactFastFaceSum
public import Asymptotics.Families.FKMLSupport
import all Asymptotics.Families.FKMLContactGapBothDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Stationarity along the fitted FKML endpoint interval

If both physical parameters are free we keep the other shape fixed.
With one physical parameter held we compensate the other shape to
keep the support fixed. A slack optimum has zero total derivative.

## Deviations
The compensating path requires the opposite shape to be free and
interior. No such condition on freedom is needed with both physical
parameters free.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLJoint (Pair ShapeRange trialProb component numerator)
namespace FastFace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

variable {n : ℕ} {w : Ω} {q : Chart} {a b R e : ℝ}

def upper (q : Chart) := q.1.1 + q.1.2/q.2.2

private def trial (e R a b : ℝ) : Chart :=
  let σ := (R-e)/(1/a+1/b)
  ((e+σ/a,σ),a,b)

private theorem trial_eq (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    trial (edge q) (upper q) q.2.1 q.2.2 = q := by
  have hs : (upper q-edge q)/(1/q.2.1+1/q.2.2) = q.1.2 := by
    rw [div_eq_iff (by positivity),upper,edge]
    ring
  simp only [trial,hs]
  simp [edge]

private theorem trial_pos (ht : trial e R a b ∈ domain) (ha : 0 < a) (hb : 0 < b)
    {x : ℝ} (hx : x ∈ Ioo e R) : 0 < density x (trial e R a b) := by
  have hl : (R-e)/(1/a+1/b)/a + (R-e)/(1/a+1/b)/b = R-e := by field_simp
  rw [density_pos_iff ht]
  exact ⟨Or.inr (Or.inl (by simp only [trial]; linarith [hx.1])),
    Or.inr (Or.inl (by simp only [trial]; linarith [hx.2]))⟩

def coeff (f : Free) (a b : ℝ) :=
  if f.loc && f.scale then 0 else heldSlope f.loc a b

def Adjustable (f : Free) := (f.loc = true ∧ f.scale = true) ∨
  ((f.loc = true ∨ f.scale = true) ∧ f.slow = true)

private theorem path (hq : q ∈ holds t f) (hf : f.fast = true) (hu : Adjustable f)
    (ha : q.2.1 ∈ Ioo (0:ℝ) 1) (hb : q.2.2 ∈ Ioo (0:ℝ) 1) :
    ∃ B : ℝ → ℝ, B q.2.1 = q.2.2 ∧ HasDerivAt B (coeff f q.2.1 q.2.2) q.2.1 ∧
      ∀ᶠ y in 𝓝 q.2.1, trial (edge q) (upper q) y (B y) ∈ holds t f := by
  have ha₀ := ha.1
  have hb₀ := hb.1
  have hs := hq.1.1
  have hl : 0 < upper q-edge q := by
    rw [upper,edge,show q.1.1+q.1.2/q.2.2-(q.1.1-q.1.2/q.2.1) = q.1.2/q.2.2+q.1.2/q.2.1 by ring]
    positivity
  have hdom {x y : ℝ} (hx : x ∈ Ioo (0:ℝ) 1) (hy : y ∈ Ioo (0:ℝ) 1) :
      trial (edge q) (upper q) x y ∈ domain := by
    have hx₀ := hx.1
    have hy₀ := hy.1
    exact ⟨by simp only [trial]; positivity,⟨by simp only [trial];linarith,hx.2.le⟩,
      ⟨by simp only [trial];linarith,hy.2.le⟩⟩
  by_cases hc : f.loc = true ∧ f.scale = true
  · refine ⟨fun _ ↦ q.2.2,rfl,by simpa [coeff,hc] using hasDerivAt_const q.2.1 q.2.2,?_⟩
    filter_upwards [Ioo_mem_nhds ha.1 ha.2] with y hy
    exact ⟨hdom hy hb,by simp [hc.1],by simp [hc.2],by simp [hf],hq.2.2.2.2⟩
  obtain ⟨hu,hslow⟩ := hu.resolve_left hc
  let S := heldScale f.loc (edge q)
  have he : S q.2.1 = q.1.2 := by
    rcases hu with h|h
    · have hs' : f.scale = false := by by_contra! hh;exact hc ⟨h,by simpa using hh⟩
      simp [S,heldScale,h,hq.2.2.1 hs']
    have h' : f.loc = false := by by_contra! hh;exact hc ⟨by simpa using hh,h⟩
    simp only [S,heldScale,h',Bool.false_eq_true,↓reduceIte,edge,hq.2.1 h']
    field_simp
    ring
  let B := fun y ↦ farShape 1 (edge q) (upper q-2) y (S y)
  have hb' : B q.2.1 = q.2.2 := by
    simp only [B,he,farShape,upper,edge]
    rw [show 1+(q.1.1+q.1.2/q.2.2-2)-1*(q.1.1-q.1.2/q.2.1+q.1.2/q.2.1-1) =
      q.1.2/q.2.2 by ring]
    field_simp
  have hD : HasDerivAt B (coeff f q.2.1 q.2.2) q.2.1 := by
    have hpos : 0 < B q.2.1 := hb'.symm ▸ hb₀
    have hd := held_deriv f.loc ha₀ (t:=1) (e:=edge q) (H:=upper q-2) hpos
    change HasDerivAt B (heldSlope f.loc q.2.1 (B q.2.1)) q.2.1 at hd
    simpa only [coeff,Bool.and_eq_true,ite_eq_right hc,hb'] using hd
  refine ⟨B,hb',hD,?_⟩
  have hbt : Tendsto B (𝓝 q.2.1) (𝓝 q.2.2) := hb' ▸ hD.continuousAt
  filter_upwards [Ioo_mem_nhds ha.1 ha.2,hbt.eventually (Ioo_mem_nhds hb.1 hb.2)] with y hy hz
  have hy₀ := hy.1
  have hz₀ := hz.1
  have hS : 0 < S y := by
    unfold S heldScale
    split
    · norm_num
    rename_i h
    have hμ := hq.2.1 (by simpa using h)
    rw [edge,hμ]
    simp only [sub_sub_cancel]
    positivity
  have he' : (upper q-edge q)/(1/y+1/B y) = S y := by
    rw [div_eq_iff (by positivity)]
    unfold B farShape
    rw [div_div_eq_mul_div]
    field_simp
    ring
  refine ⟨hdom hy hz,?_,?_,by simp [hf],by simp [hslow]⟩
  · intro h
    simp only [trial,he',S,heldScale,h,Bool.false_eq_true,↓reduceIte]
    field_simp
    ring
  · intro h
    have h' : f.loc = true := hu.resolve_right (by simp [h])
    simp only [trial,he',S,heldScale,h',↓reduceIte]

omit [IsProbabilityMeasure P] in
theorem stationary (ht : t ∈ Ico (-1:ℝ) 1) (hq : q ∈ holds t f)
    (hmax : IsMaxOn (logTotal s t n w) (holds t f) q)
    (hf : f.fast = true) (hu : Adjustable f)
    (ha : q.2.1 ∈ Ioo (0:ℝ) 1) (hb : q.2.2 ∈ Ioo (0:ℝ) 1)
    (hy : ∀ j < n, (leftGaps s 1 t).obs j w ∈ Ioo (edge q) (upper q)) :
    sumSlope s t n w q.2.1 q.2.2 (coeff f q.2.1 q.2.2) (upper q) (edge q) = 0 := by
  obtain ⟨B,hB,hD,hnear⟩ := path hq hf hu ha hb
  let e := edge q
  let R := upper q
  let x := fun j ↦ (leftGaps s 1 t).obs j w
  let g := fun a ↦ ∑ j ∈ Finset.range n, endpointLog a (B a) (R-e) (x j-e) 0
  have hd (j) (hj : j < n) : x j-e ∈ Ioo 0 (R-e) :=
    ⟨sub_pos.mpr (hy j hj).1,by exact sub_lt_sub_right (hy j hj).2 _⟩
  have hbt : Tendsto B (𝓝 q.2.1) (𝓝 q.2.2) := hB ▸ hD.continuousAt
  have he : ∀ᶠ a in 𝓝 q.2.1, g a = realTotal s t n w (trial e R a (B a)) := by
    filter_upwards [lt_mem_nhds ha.1,hbt.eventually (lt_mem_nhds hb.1)] with a ha' hb'
    exact Finset.sum_congr rfl fun j hj ↦
      (chart_log ha' hb' (hd j (Finset.mem_range.mp hj))).symm
  have hself := he.self_of_nhds
  rw [hB,trial_eq ha.1 hb.1] at hself
  have hloc : IsLocalMax g q.2.1 := by
    filter_upwards [he,hnear,lt_mem_nhds ha.1,hbt.eventually (lt_mem_nhds hb.1)]
      with a he' hh ha' hb'
    rw [he',hself]
    exact real_max s ht hq hmax hh fun j hj ↦ trial_pos hh.1 ha' hb' (hy j hj)
  apply hloc.hasDerivAt_eq_zero
  have hb' : 0 < B q.2.1 := by rw [hB]; exact hb.1
  have hg := HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦
    endpoint_curve ha.1 hb' (hd j (Finset.mem_range.mp hj)) hD
  rw [hB] at hg
  unfold sumSlope slopeTerm directional
  simp only [show ∀ x : ℝ, x-edge q+(upper q-x) = upper q-edge q by intro;ring]
  exact hg

end FastFace
end Asymptotics.FKMLContact
