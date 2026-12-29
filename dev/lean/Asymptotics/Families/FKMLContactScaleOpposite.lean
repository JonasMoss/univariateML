module

public import Asymptotics.Families.FKMLContactLocOpposite
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML scale and opposite shape with a held contact shape

Issue #142. Away from the contact the fit is stationary along each
admissible log-scale and shape direction. If a minimum pins the scale,
the opposite-shape derivative still vanishes at an interior shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def scaleOpposite : Free := ⟨false,true,false,true⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1)
    {q : Chart} {n : ℕ} {w : Ω}

include ht in
theorem scale_opposite_stationary (hq : q ∈ holds t scaleOpposite)
    (hm : IsMaxOn (logTotal s t n w) (holds t scaleOpposite) q) (hb : q.2.2 ∈ Ioo (-1:ℝ) 1) :
    ∃ u : ℕ → ℝ, (∀ j < n, u j ∈ Ico (0:ℝ) 1 ∧ physical q (u j) = (leftGaps s 1 t).obs j w) ∧
      ∑ j ∈ Finset.range n, leftScore q.2.2 1 (1-u j) = 0 :=
  opposite_stationary s ⟨ht.1,ht.2.le⟩ rfl (hq.2.2.2.1 rfl) hq hm hb

private theorem scale_opposite_interior (hq : q ∈ holds t scaleOpposite)
    (hm : IsMaxOn (logTotal s t n w) (holds t scaleOpposite) q) (hb : q.2.2 < 1)
    {u : ℕ → ℝ} (hu : ∀ j < n, u j ∈ Ioo (0:ℝ) 1 ∧ physical q (u j) = (leftGaps s 1 t).obs j w)
    (c : ℝ) (hc : q.2.2 = -1 → c = 0) :
    ∑ j ∈ Finset.range n, (scaleScore 1 q.2.2 (u j) + c*rightScore 1 q.2.2 (u j)) = 0 := by
  let v : ScoreSpace := WithLp.toLp 2 ![0,1,0,c]
  let U : Fin n → ℝ := fun j ↦ u j
  have hi (j : Fin n) : U j ∈ Ioo (0:ℝ) 1 := (hu j j.isLt).1
  have hsum (y : Chart) : logTotal s t n w y = ∑ j : Fin n, logE (physical q (U j)) y := by
    rw [logTotal,extendedTotal,← Fin.sum_univ_eq_sum_range]
    exact Finset.sum_congr rfl fun j _ ↦ by rw [show physical q (U j) = _ from (hu j j.isLt).2]
  have hf := sample_finite hq.1.1 hi
  have h0 := hf.self_of_nhds.2
  rw [move_zero] at h0
  have hr : ∀ᶠ x : ℝ in 𝓝 0, q.2.2+x*c ∈ Icc (-1:ℝ) 1 := by
    rcases hq.1.2.2.1.eq_or_lt with he|he
    · exact Eventually.of_forall fun x ↦ by simpa [hc he.symm] using hq.1.2.2
    have hl : Tendsto (fun x : ℝ ↦ q.2.2+x*c) (𝓝 0) (𝓝 q.2.2) := by
      simpa using (show Continuous (fun x : ℝ ↦ q.2.2+x*c) by fun_prop).tendsto 0
    exact hl.eventually (Icc_mem_nhds he hb)
  have hmax : IsLocalMax (fun x : ℝ ↦ sampleLog q U (x • v)) 0 := by
    have hv : Tendsto (fun x : ℝ ↦ x • v) (𝓝 0) (𝓝 0) := by
      simpa using (show Continuous (fun x : ℝ ↦ x • v) by fun_prop).tendsto 0
    filter_upwards [hv.eventually hf,hr] with x hx hx'
    have hmove : move q (x • v) ∈ holds t scaleOpposite := by
      rw [show move q (x • v) = ((q.1.1,q.1.2*exp x),q.2.1,q.2.2+x*c) by simp [move,v]]
      exact ⟨⟨mul_pos hq.1.1 (exp_pos x),hq.1.2.1,hx'⟩,hq.2.1,by simp [scaleOpposite],
        hq.2.2.2.1,by simp [scaleOpposite]⟩
    have h := isMaxOn_iff.mp hm _ hmove
    rw [hsum,hsum,hx.2,h0,EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  have h := hmax.hasDerivAt_eq_zero (sample_deriv hq.1.1 hi v)
  rw [totalScore,sum_inner] at h
  rw [← Fin.sum_univ_eq_sum_range]
  simpa [vector_inner,fullScore,projection,v,U,hq.2.2.2.1 rfl] using h

include ht in
theorem scale_opposite_dichotomy (hn : 0 < n) (hp : ∀ j < n, s.obs j w ∈ Ioo (0:ℝ) 1)
    (hq : q ∈ holds t scaleOpposite) (hm : IsMaxOn (logTotal s t n w) (holds t scaleOpposite) q)
    (hb : q.2.2 < 1) :
    1-q.1.2 = sampleMin (leftGaps s 1 t) n w ∨
    ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧
      physical q (v j) = physical (trueParam 1 t) (s.obs j w)) ∧
      ∀ c : ℝ, (q.2.2 = -1 → c = 0) →
        ∑ j ∈ Finset.range n, (scaleScore 1 q.2.2 (v j) + c*rightScore 1 q.2.2 (v j)) = 0 := by
  let g := leftGaps s 1 t
  let m := sampleMin g n w
  have hl := hq.2.1 rfl
  have ha := hq.2.2.2.1 rfl
  have he : anchored q.2.2 q.1.2 (1-q.1.2) = q := by simp [anchored,Prod.ext_iff,hl,ha]
  have hpos := fit_positive s ⟨ht.1,ht.2.le⟩ hq hm
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have hmin : m = (Finset.range n).inf' hne (fun i ↦ g.obs i w) := dite_eq_left hne
  have hu : 1-q.1.2 ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    intro i hi
    apply anchored_support ⟨hq.1.2.2.1,hb⟩ hq.1.1
    rw [he]
    exact hpos i (Finset.mem_range.mp hi)
  rcases hu.eq_or_lt with h|h
  · exact Or.inl h
  right
  let v := fun j ↦ FKMLMixed.fittedProb q (g.obs j w)
  have hv (j) (hj : j < n) : v j ∈ Ioo (0:ℝ) 1 ∧ physical q (v j) = g.obs j w := by
    have hlt : 1-q.1.2 < g.obs j w := h.trans_le (by
      rw [hmin]
      exact Finset.inf'_le (fun i ↦ g.obs i w) (Finset.mem_range.mpr hj))
    unfold v FKMLMixed.fittedProb
    split
    · rename_i hx
      exact hx.choose_spec
    rename_i hx
    have hj' : 0 < density (g.obs j w) q := hpos j hj
    rw [density,dite_eq_right hx] at hj'
    simp [contact,hl,ha,hb.ne,hlt.ne'] at hj'
  refine ⟨v,fun j hj ↦ ?_,scale_opposite_interior s hq hm hb hv⟩
  have hobs : g.obs j w = physical (trueParam 1 t) (s.obs j w) := by
    change gap 1 t (inside (s.obs j w)) = _
    rw [true_gap one_pos,inside,ite_eq_left (hp j hj)]
  rw [← hobs]
  exact hv j hj

end Asymptotics.FKMLContact
