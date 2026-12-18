module

public import Asymptotics.Families.NSBetaContact
public import Asymptotics.Edge.PairScoreSelection
public import Asymptotics.Threshold.Uniform
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# A unit beta shape with both endpoints free

Use the inclusive log likelihood at a unit shape. The lower endpoint
must equal the minimum. At a superunit opposite shape, fitting the
remaining width allows a zero distance at the minimum. At two unit
shapes the interval is the sample range.

## Deviations

Shapes are held, one equal to one and the other at least one. The
sample must be nonconstant for finite attainment.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open UnivariateML.NonstandardBeta (logLik)
open UnivariateML.Endpoint2NonstandardBeta (widthLogLik heldCompatible fixed_shapes_fit)
namespace Asymptotics.NSBetaPairContact

variable {n : ℕ} {a b : ℝ}

def feasible (x : Fin n → ℝ) (a b : ℝ) (p : ℝ × ℝ) : Prop :=
  p.1 < p.2 ∧ (∀ i, p.1 ≤ x i ∧ x i ≤ p.2) ∧
    (a = 1 ∨ ∀ i, p.1 < x i) ∧ (b = 1 ∨ ∀ i, x i < p.2)

def Winner (x : Fin n → ℝ) (a b : ℝ) (p : ℝ × ℝ) : Prop :=
  feasible x a b p ∧ ∀ q, feasible x a b q → q ≠ p →
    logLik x q.1 q.2 (a,b) < logLik x p.1 p.2 (a,b)

theorem Winner.unique {x : Fin n → ℝ} {p q : ℝ × ℝ}
    (hp : Winner x a b p) (hq : Winner x a b q) : p = q := by
  by_contra h
  exact (hp.2 q hq.1 (Ne.symm h)).not_ge (hq.2 p hp.1 h).le

noncomputable def flip (p : ℝ × ℝ) : ℝ × ℝ := (1-p.2,1-p.1)

@[simp] theorem flip_flip (p : ℝ × ℝ) : flip (flip p) = p := by simp [flip]

theorem Winner.reflect (ha : 0 < a) (hb : 0 < b)
    {x y : Fin n → ℝ} (hy : ∀ i, y i = 1 - x i)
    {p : ℝ × ℝ} (hp : Winner x a b p) : Winner y b a (flip p) := by
  have hF {u v : ℝ} {z d : Fin n → ℝ} (h : ∀ i, d i = 1 - z i)
      {q : ℝ × ℝ} (hq : feasible z u v q) : feasible d v u (flip q) := by
    refine ⟨sub_lt_sub_left hq.1 _,fun i ↦ ?_,hq.2.2.2.imp_right fun H i ↦ ?_,
      hq.2.2.1.imp_right fun H i ↦ ?_⟩
    · rw [h]; exact ⟨sub_le_sub_left (hq.2.1 i).2 _,sub_le_sub_left (hq.2.1 i).1 _⟩
    · rw [h]; exact sub_lt_sub_left (H i) _
    · rw [h]; exact sub_lt_sub_left (H i) _
  have he (q : ℝ × ℝ) :
      logLik y (flip q).1 (flip q).2 (b,a) = logLik x q.1 q.2 (a,b) := by
    unfold logLik
    apply Finset.sum_congr rfl
    intro i _
    simp only [flip,hy,sub_sub_sub_cancel_left,NSBetaOneEdge.logBeta_swap hb ha]
    ring
  refine ⟨hF hy hp.1,fun q hq hn ↦ ?_⟩
  have hy' (i : Fin n) : x i = 1 - y i := by rw [hy,sub_sub_cancel]
  have hh := hp.2 (flip q) (hF hy' hq) (fun h ↦ hn (by rw [← h,flip_flip]))
  rw [← he (flip q),flip_flip] at hh
  rw [he]
  exact hh

open UnivariateML.Endpoint (sampleMin sampleMax min_spec max_spec extrema_lt_iff)

private theorem eq_width (x : Fin n → ℝ) (L U b : ℝ) :
    logLik x L U (1,b) = widthLogLik (fun i ↦ x i - L) b 1 (U-L) := by
  simp [widthLogLik,logLik]

private theorem selector (b : ℝ) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → ℝ, Measurable f ∧ ∀ d w, 0 < w → (∀ i, d i < w) →
      (∀ v, 0 < v → (∀ i, d i < v) → v ≠ w →
        widthLogLik d b 1 v < widthLogLik d b 1 w) → f d = w := by
  let D := {p : (Fin n → ℝ) × ℝ | 0 < p.2 ∧ ∀ i, p.1 i < p.2}
  have ho : IsOpen D := by
    have hD : D = {p | 0 < p.2} ∩ ⋂ i, {p | p.1 i < p.2} := by ext; simp [D]
    rw [hD]
    exact (isOpen_lt continuous_const continuous_snd).inter
      (isOpen_iInter_of_finite fun i ↦ isOpen_lt (by fun_prop) continuous_snd)
  let F (p : (Fin n → ℝ) × ℝ) := widthLogLik p.1 b 1 p.2
  have hc (p : (Fin n → ℝ) × ℝ) (hp : p ∈ D) : ContinuousAt F p := by
    simp only [F,widthLogLik,logLik,sub_self,zero_mul,zero_add,sub_zero]
    unfold ContinuousAt
    apply tendsto_finsetSum
    intro i _
    have h := hp.1.ne'
    have hi := (sub_pos.mpr (hp.2 i)).ne'
    have hd := div_ne_zero hi h
    change ContinuousAt (fun q : (Fin n → ℝ) × ℝ ↦
      (b-1) * log ((q.2-q.1 i) / q.2) - UnivariateML.Beta.logBeta (1,b) - log q.2) p
    fun_prop (disch := assumption)
  obtain ⟨f,hf,h⟩ := Edge.PairScore.select_when_attained ho hc
  exact ⟨f,hf,fun d w hw hd hs ↦ h d w ⟨hw,hd⟩ fun v hv ↦ hs v hv.1 hv.2⟩

/-- The selected width is a strict global optimum after moving the
unit endpoint to contact. -/
theorem select_lower (hb : 1 < b) (hn : 0 < n) :
    ∃ f : (Fin n → ℝ) → ℝ, Measurable f ∧
      ∀ x : Fin n → ℝ, (∃ i j, x i ≠ x j) →
        let m := sampleMin hn x
        Winner x 1 b (m,m + f (fun i ↦ x i - m)) := by
  obtain ⟨f,hf,hs⟩ := selector b n
  refine ⟨f,hf,fun x hx ↦ ?_⟩
  intro m
  let M := sampleMax hn x
  let d (i : Fin n) := x i - m
  have hZ : 0 < M-m := sub_pos.mpr ((extrema_lt_iff hn x).mpr hx)
  have hz : heldCompatible d 1 :=
    ⟨fun i ↦ sub_nonneg.mpr ((min_spec hn x).1 i),Or.inl rfl⟩
  have hle (i : Fin n) : d i ≤ M-m := sub_le_sub_right ((max_spec hn x).1 i) _
  obtain ⟨j,hj⟩ := (max_spec hn x).2
  have he : d j = M-m := by unfold d M; rw [hj]
  have H := (fixed_shapes_fit hn hZ hz hle ⟨j,he⟩ hb.le one_pos).1
  rw [ite_eq_right hb.ne'] at H
  obtain ⟨w,⟨hw,hmax⟩,hu⟩ := H
  have hw0 := hZ.trans hw
  have hstrict (v : ℝ) (hv : M-m < v) (hne : v ≠ w) :
      widthLogLik d b 1 v < widthLogLik d b 1 w :=
    lt_of_le_of_ne (hmax hv) fun hh ↦ hne (hu v ⟨hv,fun _ h ↦ (hmax h).trans_eq hh.symm⟩)
  have hfw := hs d w hw0 (fun i ↦ (hle i).trans_lt hw)
    (fun v _ hv ↦ hstrict v (he ▸ hv j))
  change Winner x 1 b (m,m + f d)
  rw [hfw]
  have htop (i : Fin n) : x i < m + w := by
    have h : x i - m < w := (hle i).trans_lt hw
    linarith
  refine ⟨⟨lt_add_of_pos_right _ hw0,fun i ↦ ⟨(min_spec hn x).1 i,(htop i).le⟩,
    Or.inl rfl,Or.inr htop⟩,?_⟩
  rintro ⟨l,u⟩ hq hne
  have hxU : ∀ i, x i < u := hq.2.2.2.resolve_left hb.ne'
  have hl := (NSBetaEdge.lower_contact_unique hn (zero_lt_one.trans hb) x hxU).2.1 l
    (fun i ↦ (hq.2.1 i).1)
  have hu' : M-m < u-m := sub_lt_sub_right (show M < u by unfold M; rw [← hj]; exact hxU j) _
  have H : logLik x m u (1,b) ≤ logLik x m (m+w) (1,b) := by
    rw [eq_width,eq_width,add_sub_cancel_left]
    exact hmax hu'
  change logLik x l u (1,b) < logLik x m (m+w) (1,b)
  by_cases hlm : l = m
  · subst l
    rw [eq_width,eq_width,add_sub_cancel_left]
    exact hstrict _ hu' fun h ↦ hne (Prod.ext rfl (by dsimp; linarith))
  exact (hl hlm).trans_le H

theorem uniform_winner (hn : 0 < n) (x : Fin n → ℝ) (hx : ∃ i j, x i ≠ x j) :
    Winner x 1 1 (sampleMin hn x,sampleMax hn x) := by
  have h := (extrema_lt_iff hn x).mpr hx
  refine ⟨⟨h,fun i ↦ ⟨(min_spec hn x).1 i,(max_spec hn x).1 i⟩,Or.inl rfl,Or.inl rfl⟩,?_⟩
  intro q hq hne
  obtain ⟨i,hi⟩ := (min_spec hn x).2
  obtain ⟨j,hj⟩ := (max_spec hn x).2
  have hl := (hq.2.1 i).1.trans_eq hi
  have hu := hj.symm.trans_le (hq.2.1 j).2
  have hw : sampleMax hn x - sampleMin hn x < q.2 - q.1 := by
    by_contra! he
    exact hne (Prod.ext (by dsimp; linarith) (by dsimp; linarith))
  simp only [logLik,sub_self,zero_mul,zero_add,Finset.sum_const,Finset.card_univ,
    Fintype.card_fin,nsmul_eq_mul]
  exact mul_lt_mul_of_pos_left (sub_lt_sub_left (log_lt_log (sub_pos.mpr h) hw) _) (by positivity)

/-- Every winning interval touches the sample at its unit lower edge. -/
theorem Winner.lower_eq (hb : 1 ≤ b) (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∃ i j, x i ≠ x j) {p : ℝ × ℝ} (hp : Winner x 1 b p) :
    p.1 = sampleMin hn x := by
  rcases hb.eq_or_lt with rfl|h
  · exact congrArg Prod.fst (hp.unique (uniform_winner hn x hx))
  obtain ⟨_,_,H⟩ := select_lower h hn
  exact congrArg Prod.fst (hp.unique (H x hx))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def Attains (s : IIDSample P ν) (a b : ℝ) (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  ∀ n, 2 ≤ n → ∀ᵐ w ∂P, Winner (fun i : Fin n ↦ s.obs i w) a b (m.estimate n w)

def Exact (s : IIDSample P ν) (a b : ℝ) (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ Winner (fun i : Fin n ↦ s.obs i w)
    a b (m.estimate n w)}) atTop (𝓝 0)

theorem Attains.exact {s : IIDSample P ν} {m : EstimatorSequence Ω (ℝ × ℝ)}
    (h : Attains s a b m) : Exact s a b m := by
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 2] with n hn
  exact (ae_iff.mp (h n hn)).symm

noncomputable def mirror (m : EstimatorSequence Ω (ℝ × ℝ)) : EstimatorSequence Ω (ℝ × ℝ) :=
  ⟨fun n w ↦ flip (m.estimate n w),fun n ↦ by
    unfold flip
    have := m.measurable_estimate n
    fun_prop⟩

variable [IsProbabilityMeasure P]

theorem exists_lower [NullSingletonClass ν] (hb : 1 ≤ b) (s : IIDSample P ν) :
    ∃ m, Attains s 1 b m := by
  have H (n : ℕ) : ∃ f : Ω → ℝ × ℝ, Measurable f ∧ (2 ≤ n →
      ∀ᵐ w ∂P, Winner (fun i : Fin n ↦ s.obs i w) 1 b (f w)) := by
    by_cases hn : 2 ≤ n
    · have hn' : 0 < n := by omega
      have hl := Threshold.aemeasurable_sampleMin s n
      have hx := Threshold.ae_nonconstant s hn
      rcases hb.eq_or_lt with rfl|hb
      · have hu : AEMeasurable (Threshold.sampleMax s n) P :=
          (Threshold.aemeasurable_sampleMin (Threshold.reflectedSample s) n).neg
        have hm := hl.prodMk hu
        refine ⟨_,hm.measurable_mk,fun _ ↦ ?_⟩
        filter_upwards [hm.ae_eq_mk,hx] with w hw he
        rw [← hw]
        rw [Threshold.sampleMin_eq_fin s hn',Threshold.sampleMax_eq_fin s hn']
        exact uniform_winner hn' _ he
      obtain ⟨f,hf,h⟩ := select_lower hb hn'
      have hd : AEMeasurable (fun w (i : Fin n) ↦ s.obs i w - Threshold.sampleMin s n w) P :=
        aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable.sub hl
      have hm := hl.prodMk (hl.add (hf.comp_aemeasurable hd))
      refine ⟨_,hm.measurable_mk,fun _ ↦ ?_⟩
      filter_upwards [hm.ae_eq_mk,hx] with w hw he
      rw [← hw]
      change Winner _ 1 b (Threshold.sampleMin s n w,Threshold.sampleMin s n w +
        f (fun i ↦ s.obs i w - Threshold.sampleMin s n w))
      rw [Threshold.sampleMin_eq_fin s hn']
      exact h _ he
    exact ⟨fun _ ↦ 0,measurable_const,fun h ↦ (hn h).elim⟩
  choose f hf hw using H
  exact ⟨⟨f,hf⟩,hw⟩

end Asymptotics.NSBetaPairContact
end
