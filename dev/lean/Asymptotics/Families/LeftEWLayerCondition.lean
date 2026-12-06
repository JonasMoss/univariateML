module
public import Asymptotics.Families.LeftEWLayerPerturb

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEWLayerCondition
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open Twopiece4GedPathLaw Twopiece4UniformSoftmin Twopiece4GedRaceConvergence
open LeftEWLayerLaw LeftEWLayerEnvelope LeftEWLayerPerturb LeftEWLayerSlope

def assemble (z : Z) : ℕ→ℝ
  | 0 => z.2.1
  | 1 => z.2.2
  | k+2 => z.1 k

theorem assemble_measurable : Measurable assemble := by
  apply Measurable.of_eval
  intro i
  rcases i with _|_|i
  · exact measurable_snd.fst
  · exact measurable_snd.snd
  · exact (measurable_pi_apply i).comp measurable_fst

theorem assemble_headTail (x : ℕ→ℝ) : assemble (headTail x)=x := by
  funext i
  rcases i with _|_|i <;> rfl

def shuffle (j : ℕ) : Equiv.Perm ℕ :=
  (Equiv.swap 0 (j+2)).trans (Equiv.swap 1 (j+3))

theorem shuffle_first (j : ℕ) : shuffle j (j+2)=0 := by
  simp [shuffle,Equiv.swap_apply_def,show j+2≠0 by omega,show 0≠j+3 by omega]

theorem shuffle_second (j : ℕ) : shuffle j (j+3)=1 := by
  simp [shuffle,Equiv.swap_apply_def,show j+3≠0 by omega,show j+3≠j+2 by omega]

def rebuild (j : ℕ) (z : Z) : ℕ→ℝ := assemble z ∘ shuffle j

theorem rebuild_measurable (j : ℕ) : Measurable (rebuild j) :=
  Measurable.of_eval fun k ↦ (measurable_pi_apply (shuffle j k)).comp assemble_measurable

theorem rebuild_law (j : ℕ) : law.map (rebuild j)=stdExpSpace := by
  have h : stdExpSpace.map (fun x : ℕ→ℝ ↦ x ∘ shuffle j)=stdExpSpace := by
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    change stdExpSpace.map (fun x : ℕ→ℝ ↦ fun i ↦ x (shuffle j i))=stdExpSpace
    rw [stdExpSpace_def,Measure.map_infinitePi_infinitePi_of_inj (shuffle j).injective]
  have hA : law.map assemble=stdExpSpace := by
    rw [← headTail_law,Measure.map_map assemble_measurable headTail_measurable]
    simp [Function.comp_def,assemble_headTail,Measure.map_id]
  calc
    law.map (rebuild j) = (law.map assemble).map (fun x : ℕ→ℝ ↦ fun i ↦ x (shuffle j i)) := by
      rw [Measure.map_map (Measurable.of_eval fun k ↦ measurable_pi_apply (shuffle j k)) assemble_measurable]
      rfl
    _ = _ := by rw [hA]; exact h

theorem rebuild_first (j : ℕ) (z : Z) : rebuild j z (j+2)=z.2.1 := by
  change assemble z (shuffle j (j+2))=_
  rw [shuffle_first]; rfl

theorem rebuild_second (j : ℕ) (z : Z) : rebuild j z (j+3)=z.2.2 := by
  change assemble z (shuffle j (j+3))=_
  rw [shuffle_second]; rfl

theorem rebuild_adjust (j : ℕ) (w : ℕ→ℝ) (b t a : ℝ) :
    adjust (rebuild j (w,(t,b-t))) j a = rebuild j (w,(a,b-a)) := by
  funext k
  by_cases h1 : k=j+2
  · subst k
    simp [adjust,rebuild_first]
  · by_cases h2 : k=j+3
    · subst k
      simp [adjust,h1,rebuild_first,rebuild_second]
    · have hs0 : shuffle j k≠0 := fun h ↦ h1 ((shuffle j).injective (h.trans (shuffle_first j).symm))
      have hs1 : shuffle j k≠1 := fun h ↦ h2 ((shuffle j).injective (h.trans (shuffle_second j).symm))
      simp only [adjust,h1,h2,ite_eq_right,rebuild,Function.comp_apply]
      rcases h : shuffle j k with _|_|i
      · exact (hs0 h).elim
      · exact (hs1 h).elim
      · rfl

variable {d R S : ℝ}
local notation "T" => Window d R S

def condEvent (hd : 0<d) (hR : 0<R) (hS : 0≤S) (j : ℕ) : Set (ℕ→ℝ) :=
  {x | x∈good → goodActive (limitPath d R S hd hR hS x) (slopePath hd (gap x (j+1)))}

theorem condEvent_measurable (hd : 0<d) (hR : 0<R) (hS : 0≤S) (j : ℕ) :
    MeasurableSet (condEvent hd hR hS j) := by
  let F (x : ℕ→ℝ) : C(T,ℝ)×C(T,ℝ) := (limitPath d R S hd hR hS x,slopePath hd (gap x (j+1)))
  have hF : Measurable F := (limitPath_measurable d R S hd hR hS).prodMk
    ((slopePath_measurable hd).comp (gap_measurable (j+1)))
  change MeasurableSet {x | x∈good → F x∈{z | goodActive z.1 z.2}}
  rw [show {x | x∈good → F x∈{z | goodActive z.1 z.2}} =
    goodᶜ ∪ F ⁻¹' {z | goodActive z.1 z.2} by ext x; simp [imp_iff_not_or]]
  exact good_measurable.compl.union (goodActive_measurable.preimage hF)

theorem cond_line (hd : 0<d) (hR : 0<R) (hS : 0≤S) (j : ℕ)
    (w : ℕ→ℝ) (b : ℝ) :
    ∀ᵐ t ∂volume,rebuild j (w,(t,b-t))∈condEvent hd hR hS j := by
  by_cases h : ∃ t : ℝ,rebuild j (w,(t,b-t))∈good
  · obtain ⟨t0,ht0⟩ := h
    let x := rebuild j (w,(t0,b-t0))
    let H := restPath hd hR hS x j
    let c := gap x (j+1)-t0
    have hA := (measurePreserving_add_right (volume : Measure ℝ) c).quasiMeasurePreserving.ae
      (ae_goodActive H hd)
    filter_upwards [hA] with t ht hgood
    let y := rebuild j (w,(t,b-t))
    have h1 : 0<t := by simpa [y,rebuild_first] using hgood.1 (j+2)
    have h2 : t<x (j+2)+x (j+3) := by
      have H := hgood.1 (j+3)
      change 0<rebuild j (w,(t,b-t)) (j+3) at H
      rw [rebuild_second] at H
      dsimp [x]
      rw [rebuild_first,rebuild_second]
      linarith
    have hy : y=adjust x j t := (rebuild_adjust j w b t0 t).symm
    have hrest : restPath hd hR hS y j=H := hy ▸ restPath_adjust hd hR hS ht0 j h1 h2
    have hg : gap y (j+1)=t+c := by
      rw [hy,adjust_gap,ite_eq_left rfl]
      dsimp [c,x]
      rw [rebuild_first]
      ring
    have hL : limitPath d R S hd hR hS y=H-LeftEWLayerEnvelope.markPath hd (t+c) := by
      unfold restPath at hrest
      rw [hg] at hrest
      exact eq_sub_of_add_eq hrest
    change goodActive (limitPath d R S hd hR hS y) (slopePath hd (gap y (j+1)))
    rw [hg,hL]
    exact ht
  · exact ae_of_all _ fun t ht ↦ (h ⟨t,ht⟩).elim

theorem condEvent_ae (hd : 0<d) (hR : 0<R) (hS : 0≤S) (j : ℕ) :
    ∀ᵐ x ∂stdExpSpace,x∈condEvent hd hR hS j := by
  let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
  let E := condEvent hd hR hS j
  have hE := condEvent_measurable hd hR hS j
  have h : ∀ᵐ z ∂law,rebuild j z∈E := by
    unfold law
    apply (Measure.ae_prod_iff_ae_ae (hE.preimage (rebuild_measurable j))).2
    apply ae_of_all
    intro w
    let f (z : ℝ×ℝ) := rebuild j (w,(z.2,z.1-z.2))
    have hf : Measurable f := (rebuild_measurable j).comp
      (measurable_const.prodMk (measurable_snd.prodMk (measurable_fst.sub measurable_snd)))
    have hA : ∀ᵐ z ∂(volume:Measure ℝ).prod volume,f z∈E := by
      apply (Measure.ae_prod_iff_ae_ae (hE.preimage hf)).2
      exact ae_of_all _ (fun b ↦ cond_line hd hR hS j w b)
    have hshear : MeasurePreserving (fun z : ℝ×ℝ ↦ (z.1+z.2,z.1))
        ((volume:Measure ℝ).prod volume) (volume.prod volume) :=
      (Measure.measurePreserving_swap (μ:=(volume:Measure ℝ)) (ν:=volume)).comp
        (measurePreserving_prod_add (volume:Measure ℝ) volume)
    have hExp : expMeasure 1 ≪ (volume:Measure ℝ) := by
      unfold expMeasure gammaMeasure
      exact withDensity_absolutelyContinuous _ _
    have hgood := (hExp.prod hExp).ae_le (hshear.quasiMeasurePreserving.ae hA)
    filter_upwards [hgood] with z hz
    change rebuild j (w,(z.1,z.2))∈E
    change rebuild j (w,(z.1,z.1+z.2-z.1))∈E at hz
    rwa [add_sub_cancel_left] at hz
  have H : ∀ᵐ x ∂law.map (rebuild j),x∈E :=
    (ae_map_iff (rebuild_measurable j).aemeasurable hE).2 h
  rwa [rebuild_law] at H

theorem gap_atTop {x : ℕ→ℝ} (hx : x∈good) :
    Tendsto (fun j ↦ gap x (j+1)) atTop atTop := by
  obtain ⟨N,hN⟩ := hx.2
  apply tendsto_atTop.2
  intro b
  obtain ⟨k,hk⟩ := exists_nat_gt (2*b)
  filter_upwards [eventually_ge_atTop (max N k)] with i hi
  have H := hN (i+1) (by omega)
  rw [gap_eq x hx.1]
  have hkN : k ≤ i + 1 := by omega
  have hh : (k:ℝ) ≤ ((i+1:ℕ):ℝ) := Nat.cast_le.mpr hkN
  linarith [hx.1 1]

theorem ae_active_unique (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    ∀ᵐ x ∂stdExpSpace,
      let f := limitPath d R S hd hR hS x
      (∀ p : T,value f=f p → 0<value f) ∧
      ∀ p q : T,value f=f p → value f=f q → p=q := by
  have h : ∀ᵐ x ∂stdExpSpace,∀ j,x∈condEvent hd hR hS j :=
    ae_all_iff.2 (condEvent_ae hd hR hS)
  filter_upwards [good_ae,h] with x hx hh
  dsimp only
  refine ⟨(hh 0 hx).1,fun p q hp hq ↦ ?_⟩
  have he : ∀ j,markSlope ((p.1:ℝ),(p.2:ℝ)) (gap x (j+1))=
      markSlope ((q.1:ℝ),(q.2:ℝ)) (gap x (j+1)) := fun j ↦ (hh j hx).2 p q hp hq
  have eq := slope_identifies (gap_atTop hx) (hd.trans_le p.1.prop.1)
    (hd.trans_le q.1.prop.1) he
  exact Prod.ext (Subtype.ext (congrArg Prod.fst eq)) (Subtype.ext (congrArg Prod.snd eq))

noncomputable def closePath (f : C(T,ℝ)) : C(Unit ⊕ T,ℝ) :=
  ⟨Sum.elim (fun _ ↦ 0) f,continuous_const.sumElim f.continuous⟩

#print axioms ae_active_unique
#print axioms condEvent_ae
#print axioms rebuild_law
end Asymptotics.LeftEWLayerCondition
