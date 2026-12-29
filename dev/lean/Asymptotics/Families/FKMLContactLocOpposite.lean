module

public import Asymptotics.Families.FKMLContactLocScaleFractionalSample
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML location and opposite shape with a held contact shape

Issue #142. Every tied minimum stays on the contact as the opposite
shape moves. Its log density is constant along this direction.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

def locOpposite : Free := ⟨true,false,false,true⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

def oppositeShift (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  t * sampleMin (leftGaps s 1 t) n w + t / (Q n w).2.2 - 1

theorem loc_opposite_pin [IsProbabilityMeasure P] (ht : t ∈ Ico (-1:ℝ) 1)
    (h : GlobalFit s t locOpposite Q) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, (Q n w).1.1 - (Q n w).1.2 =
      sampleMin (leftGaps s 1 t) n w :=
  pin_ae ht s (f:=locOpposite) rfl rfl h

private def oppositeDir : ScoreSpace := WithLp.toLp 2 ![0,0,0,1]

variable {q : Chart} {u : ℝ}

private theorem opposite_move (q : Chart) (x : ℝ) :
    move q (x • oppositeDir) = (q.1,q.2.1,q.2.2+x) := by
  simp [move,oppositeDir]

private theorem opposite_mem {f : Free} (hf : f.slow = true)
    (hq : q ∈ holds t f) (hb : q.2.2 ∈ Ioo (-1:ℝ) 1) :
    ∀ᶠ x : ℝ in 𝓝 0, move q (x • oppositeDir) ∈ holds t f := by
  have h : Tendsto (fun x : ℝ ↦ q.2.2+x) (𝓝 0) (𝓝 q.2.2) := by
    simpa using (show Continuous (fun x : ℝ ↦ q.2.2+x) by fun_prop).tendsto 0
  filter_upwards [h.eventually (Ioo_mem_nhds hb.1 hb.2)] with x hx
  rw [opposite_move]
  exact ⟨⟨hq.1.1,hq.1.2.1,hx.1.le,hx.2.le⟩,hq.2.1,hq.2.2.1,
    hq.2.2.2.1,by simp [hf]⟩

private theorem opposite_log {f : Free} (hf : f.slow = true) (ha : q.2.1 = 1)
    (hq : q ∈ holds t f) (hb : q.2.2 ∈ Ioo (-1:ℝ) 1)
    (hu : u ∈ Ico (0:ℝ) 1) :
    (∀ᶠ x : ℝ in 𝓝 0, 0 < density (physical q u) (move q (x • oppositeDir))) ∧
    HasDerivAt (fun x : ℝ ↦ logAt q u (x • oppositeDir)) (leftScore q.2.2 1 (1-u)) 0 := by
  rcases hu.1.eq_or_lt with h|h
  · subst u
    have hd : ∀ᶠ x : ℝ in 𝓝 0, density (physical q 0) (move q (x • oppositeDir)) =
        (2*q.1.2)⁻¹ := by
      filter_upwards [opposite_mem hf hq hb] with x hx
      rw [contact_eq hx.1 (.inl ⟨by rw [opposite_move]; exact ha,?_⟩),opposite_move]
      rw [opposite_move]
      simp [physical,ha,tail]
      ring
    have hs := hq.1.1
    refine ⟨hd.mono (fun _ hx ↦ hx.symm ▸ (by positivity : 0 < (2*q.1.2)⁻¹)),?_⟩
    rw [show leftScore q.2.2 1 (1-0) = 0 by simp [leftScore,velocity]]
    apply (hasDerivAt_const (0:ℝ) (log (2*q.1.2)⁻¹)).congr_of_eventuallyEq
    filter_upwards [hd] with x hx
    simp only [logAt,hx]
  have hp : u ∈ Ioo (0:ℝ) 1 := ⟨h,hu.2⟩
  obtain ⟨_,_,_,he⟩ := local_formula hq.1.1 hp
  have ht : Tendsto (fun x : ℝ ↦ x • oppositeDir) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun x : ℝ ↦ x • oppositeDir) by fun_prop).tendsto 0
  refine ⟨(ht.eventually he).mono (fun _ hh ↦ hh.2.1),?_⟩
  simpa [vector_inner,fullScore,projection,oppositeDir,rightScore,ha] using
    logAt_deriv hq.1.1 hp oppositeDir

/-- The opposite-shape direction leaves the fitted contact in place.
The log derivative at the contact is zero even if several observations tie. -/
theorem opposite_stationary {f : Free} (ht : t ∈ Icc (-1:ℝ) 1) {n : ℕ} {w : Ω}
    (hs : f.slow = true) (ha : q.2.1 = 1)
    (hq : q ∈ holds t f) (hm : IsMaxOn (logTotal s t n w) (holds t f) q)
    (hb : q.2.2 ∈ Ioo (-1:ℝ) 1) :
    ∃ u : ℕ → ℝ, (∀ j < n, u j ∈ Ico (0:ℝ) 1 ∧ physical q (u j) = (leftGaps s 1 t).obs j w) ∧
      ∑ j ∈ Finset.range n, leftScore q.2.2 1 (1-u j) = 0 := by
  let g := leftGaps s 1 t
  have hp := fit_positive s ht hq hm
  have hx (j) (hj : j < n) : ∃ u ∈ Ico (0:ℝ) 1, physical q u = g.obs j w := by
    have h : 0 < density (g.obs j w) q := hp j hj
    unfold density at h
    split at h
    · rename_i he
      obtain ⟨u,hu,hx⟩ := he
      exact ⟨u,⟨hu.1.le,hu.2⟩,hx⟩
    refine ⟨0,⟨le_rfl,one_pos⟩,?_⟩
    by_contra hne
    have h0 : physical q 0 = q.1.1-q.1.2 := by simp [physical,ha,tail]; ring
    rw [h0] at hne
    simp [contact,hb.2.ne,Ne.symm hne] at h
  choose! u hu using hx
  refine ⟨u,hu,?_⟩
  have hd (j) (hj : j ∈ Finset.range n) :=
    opposite_log hs ha hq hb (hu j (Finset.mem_range.mp hj)).1
  have he : ∀ᶠ x : ℝ in 𝓝 0, ∀ j < n, 0 < density (g.obs j w) (move q (x • oppositeDir)) := by
    filter_upwards [(eventually_all_finset (Finset.range n)).mpr fun j hj ↦ (hd j hj).1]
      with x hx j hj
    rw [← (hu j hj).2]
    exact hx j (Finset.mem_range.mpr hj)
  have hf (x : ℝ) (hx : ∀ j < n, 0 < density (g.obs j w) (move q (x • oppositeDir))) :
      logTotal s t n w (move q (x • oppositeDir)) =
        ((∑ j ∈ Finset.range n, logAt q (u j) (x • oppositeDir) : ℝ) : EReal) := by
    rw [logTotal,total_real _ _ _ _ hx]
    congr 1
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    rw [logAt,(hu j (Finset.mem_range.mp hj)).2]
  have hz := hf 0 he.self_of_nhds
  rw [zero_smul,move_zero] at hz
  have hmax : IsLocalMax (fun x : ℝ ↦ ∑ j ∈ Finset.range n, logAt q (u j) (x • oppositeDir)) 0 := by
    filter_upwards [he,opposite_mem hs hq hb] with x hx hm'
    have h := isMaxOn_iff.mp hm _ hm'
    rw [hf x hx,hz,EReal.coe_le_coe_iff] at h
    simpa only [zero_smul] using h
  exact hmax.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦ (hd j hj).2)

theorem loc_opposite_stationary (ht : t ∈ Ico (-1:ℝ) 1) {n : ℕ} (hn : 0 < n) {w : Ω}
    (hq : q ∈ holds t locOpposite) (hm : IsMaxOn (logTotal s t n w) (holds t locOpposite) q)
    (hb : q.2.2 ∈ Ioo (0:ℝ) 1) :
    q = ((1+sampleMin (leftGaps s 1 t) n w,1),1,q.2.2) ∧
    ∃ u : ℕ → ℝ, (∀ j < n, u j ∈ Ico (0:ℝ) 1 ∧ physical q (u j) = (leftGaps s 1 t).obs j w) ∧
      ∑ j ∈ Finset.range n, leftScore q.2.2 1 (1-u j) = 0 := by
  have ha := hq.2.2.2.1 rfl
  have hs := hq.2.2.1 rfl
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  have hpin := pin_location s ht' hn rfl hq hm ha hb.2
  refine ⟨by rw [← hpin]; simp [Prod.ext_iff,hs,ha],?_⟩
  exact opposite_stationary s ht' rfl ha hq hm ⟨by linarith [hb.1],hb.2⟩

open Asymptotics.FKMLMixed

variable [IsProbabilityMeasure P]

theorem loc_opposite_sample (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      let b := (Q n w).2.2
      let p := fun j ↦ (fromSide s true).obs j w
      0 < n ∧ 0 ≤ m ∧ b ∈ Ioo (0:ℝ) 1 ∧ Q n w = ((1+m,1),1,b) ∧
      (∀ j, (rightGaps s 1 t).obs j w = gap t 1 (p j)) ∧
      (∀ j < n, p j ∈ Ioo (0:ℝ) 1) ∧
      ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧
        gap t 1 (p j) + oppositeShift s t Q n w = t/b * gap b 1 (v j)) ∧
      ∑ j ∈ Finset.range n, leftScore b 1 (v j) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hb : Consistent P (fun n w ↦ (Q n w).2.2) t := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).snd.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h] with w hw
    exact hw.snd_nhds.snd_nhds
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds t locOpposite ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t locOpposite) (Q i.1 i.2) ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,hu⟩
  filter_upwards [hf,(highProbability_tendsto hb).eventually (Ioo_mem_nhds ht0 ht.2)] with i hi hi'
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  let n := i.1
  let w := i.2
  let q := Q n w
  let m := sampleMin (leftGaps s 1 t) n w
  let b := q.2.2
  let p := fun j ↦ (fromSide s true).obs j w
  obtain ⟨ha,u,hu,hz⟩ := loc_opposite_stationary s hr hn hq hmax hi'
  have hg (j : ℕ) : (rightGaps s 1 t).obs j w = gap t 1 (p j) := by
    simp only [p,w,rightGaps,inside,ite_eq_left (hp j),fromSide_obs s true hp j,mark,↓reduceIte]
  refine ⟨hn,loc_scale_min_nonneg s hr hn,hi',ha,hg,?_,fun j ↦ 1-u j,?_,hz⟩
  · intro j _
    change (fromSide s true).obs j i.2 ∈ Ioo (0:ℝ) 1
    rw [fromSide_obs s true hp]
    exact mark_mem true (hp j)
  intro j hj
  obtain ⟨hj',he⟩ := hu j hj
  refine ⟨⟨sub_pos.mpr hj'.2,sub_le_self _ hj'.1⟩,?_⟩
  change physical q (u j) = gap 1 t (inside (s.obs j w)) at he
  have he' : q = shifted b m := ha
  rw [he',shifted_physical,inside,ite_eq_left (hp j)] at he
  have h₁ := contact_gap_complement ht0 (p j)
  have hb0 : 0 < b := hi'.1
  have h₂ := contact_gap_complement hb0 (1-u j)
  rw [show 1-p j = s.obs j w by
    simp only [p,w,fromSide_obs s true hp j,mark,↓reduceIte,sub_sub_cancel]] at h₁
  rw [sub_sub_cancel] at h₂
  change gap t 1 (p j) + (t*m+t/b-1) = t/b*gap b 1 (1-u j)
  field_simp
  linear_combination b*h₁ - t*h₂ + t*b*he

end Asymptotics.FKMLContact
