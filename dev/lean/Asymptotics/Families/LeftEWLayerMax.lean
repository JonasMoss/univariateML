module
public import Asymptotics.Families.LeftEWLayerFitted

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerMax
open LeftLayerKernel LayerKernel
open scoped LeftLayerKernel.EW
open LeftEWLayerFitted LeftEWLayerWindow LeftEWLayerLaw LeftEWLayerCondition
open LeftEWLayerSample LeftEWPowerClosedRate LeftEWPowerSelect LeftEWPowerTight WeibullClan
open scoped LeftEWLayerWindow

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {a d R S : ℝ}
local notation "T" => Window d R S
local notation "U" => ClosedWindow d R S

noncomputable def clamp (hR : d≤R) (hS : 0≤S) (p : ℝ×ℝ) : T :=
  (⟨max d (min R p.1),⟨le_max_left _ _,max_le hR (min_le_left _ _)⟩⟩,
    ⟨max 0 (min S p.2),⟨le_max_left _ _,max_le hS (min_le_left _ _)⟩⟩)

theorem clamp_continuous (hR : d≤R) (hS : 0≤S) : Continuous (clamp hR hS) :=
  ((continuous_const.max (continuous_const.min continuous_fst)).subtype_mk _).prodMk
    ((continuous_const.max (continuous_const.min continuous_snd)).subtype_mk _)

theorem clamp_eq (hR : d≤R) (hS : 0≤S) (p : T) :
    clamp hR hS ((p.1:ℝ),(p.2:ℝ))=p := by
  apply Prod.ext <;> apply Subtype.ext
  · simp [clamp,min_eq_right p.1.prop.2,max_eq_right p.1.prop.1]
  · simp [clamp,min_eq_right p.2.prop.2,max_eq_right p.2.prop.1]

noncomputable def pick (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (z : C(U,ℝ)×(ℝ×ℝ)) : U :=
  if z.2=(0,0) then Sum.inl ()
  else if z.2∈Icc d R ×ˢ Icc 0 S then Sum.inr (clamp hR hS z.2)
  else selector d R S z.1

theorem pick_meas (hd : 0<d) (hR : d≤R) (hS : 0≤S) :
    Measurable (pick hd hR hS) := by
  unfold pick
  exact measurable_const.ite (measurableSet_eq_fun measurable_snd measurable_const)
    ((continuous_inr.measurable.comp ((clamp_continuous hR hS).measurable.comp measurable_snd)).ite
      ((measurableSet_Icc.prod measurableSet_Icc).preimage measurable_snd)
      (selector_measurable.comp measurable_fst))

theorem pick_coords (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (f : C(U,ℝ)) (p : U) : pick hd hR hS (f,coords p)=p := by
  cases p with
  | inl u => simp [pick,coords]
  | inr q =>
    have h : ((q.1:ℝ),(q.2:ℝ))≠((0:ℝ),(0:ℝ)) := by
      intro he
      exact (hd.trans_le q.1.prop.1).ne' (congrArg Prod.fst he)
    have h' : ((q.1:ℝ),(q.2:ℝ))∈Icc d R ×ˢ Icc 0 S := ⟨q.1.prop,q.2.prop⟩
    simp only [pick,coords,Sum.elim_inr,ite_eq_right h,ite_eq_left h',clamp_eq]

theorem pick_outside (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (f : C(U,ℝ)) (p : ℝ×ℝ) (hp : p∉range (coords (d:=d) (R:=R) (S:=S))) :
    pick hd hR hS (f,p)=selector d R S f := by
  have h0 : p≠(0,0) := fun h ↦ hp ⟨Sum.inl (),h.symm⟩
  have h1 : p∉Icc d R ×ˢ Icc 0 S := fun h ↦ hp ⟨Sum.inr (⟨p.1,h.1⟩,⟨p.2,h.2⟩),rfl⟩
  simp only [pick,ite_eq_right h0,ite_eq_right h1]

noncomputable def windowPick (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param)
    (n : ℕ) (w : Ω) : U :=
  pick hd hR hS (closePath (fittedPath hd s m n w),fitCoords s m n w)

theorem windowPick_meas (hd : 0<d) (hR : d≤R) (hS : 0≤S)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param) (n : ℕ) :
    AEMeasurable (windowPick hd hR hS s m n) P :=
  (pick_meas hd hR hS).comp_aemeasurable
    ((closePath_continuous.measurable.comp_aemeasurable (fittedPath_meas hd s m n)).prodMk
      (fitCoords_meas s m n))

theorem rate_positive {n : ℕ} {y : Fin n→ℝ} {q : ExpWeibull.Param} (hq : closedDomain y q) :
    0<rate q := by
  rcases hq with h|h
  · simpa [rate,h.1.ne'] using mul_pos h.1 h.2
  · simpa [rate,h.1] using h.2.2

theorem compare_at_rate (ha : 0<a) {n : ℕ} (hn : 0<n) (y : Fin n→ℝ)
    {A : ℝ} (hA : 0<A) (p : T) (hd : 0<d) :
    let b := (n:ℝ)*a/(p.1:ℝ)
    let q : ExpWeibull.Param := (b,contact y-(p.2:ℝ)/b,A/b)
    q∈chartDomain ∧
      F y q-sharp y A (contact y) =
        markGain hn (fun i ↦ -(n:ℝ)*a*y i) (A/a) (p.1,p.2) := by
  dsimp only
  let b := (n:ℝ)*a/(p.1:ℝ)
  have hp : 0<(p.1:ℝ) := hd.trans_le p.1.prop.1
  have hb : 0<b := div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hp
  let q : ExpWeibull.Param := (b,contact y-(p.2:ℝ)/b,A/b)
  have hq : q∈chartDomain := ⟨hb,div_pos hA hb⟩
  refine ⟨hq,?_⟩
  have H := exact_gain hn y ha hq
  dsimp only at H
  have hB : q.1*q.2.2=A := by dsimp [q]; field_simp [hb.ne']
  have hW : (n:ℝ)*a/q.1=(p.1:ℝ) := by dsimp [q,b]; field_simp [ha.ne',Nat.cast_ne_zero.mpr hn.ne',hp.ne']
  have hZ : q.1*(contact y-q.2.1)=(p.2:ℝ) := by dsimp [q]; field_simp [hb.ne']; ring
  rwa [hB,hW,hZ] at H

theorem actual_value (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    closePath (fittedPath hd s m n w) p =
      LeftEWPowerSelect.value (data s n w) (m.estimate n w)-
      sharp (data s n w) (rate (m.estimate n w)) (contact (data s n w)) := by
  let q := m.estimate n w
  let y := data s n w
  rcases hf.1 with hq|hq
  · rcases p with u|p
    · have h : (n:ℝ)*a/q.1=0 := by
        have H := congrArg Prod.fst hp
        simpa [fitCoords,q,hq.1.ne',coords] using H.symm
      exact False.elim ((div_pos (mul_pos (Nat.cast_pos.mpr hn) ha) hq.1).ne' h)
    · have hp' : ((p.1:ℝ),(p.2:ℝ))=((n:ℝ)*a/q.1,q.1*(contact y-q.2.1)) := by
        simpa [fitCoords,q,y,hq.1.ne',coords] using hp
      have he := exact_gain hn y ha hq
      simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,ratePath,dite_eq_left hn,
        ratio,rate,hq.1.ne',ite_eq_right,LeftEWPowerSelect.value]
      change markGain hn (LeftGammaRace.marks s n w) (q.1*q.2.2/a) (p.1,p.2)=_
      have hmark : LeftGammaRace.marks s n w=fun i ↦ -(n:ℝ)*a*y i := by
        funext i
        unfold LeftGammaRace.marks y data
        ring
      rw [hmark,hp']
      exact he.symm
  · have h0 : fitCoords s m n w=(0,0) := by simp [fitCoords,q,hq.1]
    cases p with
    | inl u =>
      simp [closePath,LeftEWPowerSelect.value,rate,q,hq.1,hq.2.1]
      change 0=sharp y q.2.2 (contact y)-sharp y q.2.2 (contact y)
      rw [sub_self]
    | inr p =>
      have H := congrArg Prod.fst (hp.trans h0)
      exact False.elim ((hd.trans_le p.1.prop.1).ne' H)

theorem fit_max (ha : 0<a) {n : ℕ} (hn : 0<n)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω ExpWeibull.Param) (w : Ω)
    (hd : 0<d) (hf : fitEvent s m n w) {p : U} (hp : coords p=fitCoords s m n w) :
    IsMaxOn (closePath (fittedPath hd s m n w)) univ p := by
  intro t _
  rw [actual_value ha hn s m w hd hf hp]
  let y := data s n w
  let q := m.estimate n w
  let A := rate q
  have hA : 0<A := rate_positive hf.1
  cases t with
  | inl u =>
    change 0≤_
    exact sub_nonneg.mpr (sharp_dominated hn y hf.2.1 hA (le_maxObs y))
  | inr t =>
    have H := compare_at_rate ha hn y hA t hd
    dsimp only at H
    have hv := hf.2.1 ⟨_,H.1,rfl⟩
    have he : closePath (fittedPath hd s m n w) (Sum.inr t)=
        markGain hn (fun i ↦ -(n:ℝ)*a*y i) (A/a) (t.1,t.2) := by
      simp only [closePath,ContinuousMap.coe_mk,Sum.elim_inr,fittedPath,ratePath,dite_eq_left hn,ratio]
      congr 1
      funext i
      unfold LeftGammaRace.marks y data
      ring
    change closePath (fittedPath hd s m n w) (Sum.inr t)≤LeftEWPowerSelect.value y q-sharp y A (contact y)
    rw [he,← H.2]
    exact sub_le_sub_right hv _

#print axioms fit_max
end Asymptotics.LeftEWLayerMax
