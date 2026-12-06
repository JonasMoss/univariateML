module
public import Asymptotics.Families.Twopiece4ExponentialRace
public import Asymptotics.Families.Twopiece4SgedMarkedUniform
public import Asymptotics.Families.Twopiece4GedPathLaw
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Twopiece4MarkedRace
open Twopiece4ExponentialRace Twopiece4SgedMarkedUniform Threshold

noncomputable def signProduct (n : ℕ) (w : ℝ) : Measure (Fin n→Bool) :=
  Measure.pi fun _ ↦ signLaw w

/-- Marking an exponential race by iid labels preserves the law of
every simultaneously permutation-invariant statistic of the labelled
sample. No ordering of the labels themselves is imposed. -/
theorem marked_arrivals_lintegral (n : ℕ) {r w : ℝ} (hr : 0<r) (hw : w∈Icc (0:ℝ) 1)
    (F : ((Fin n→Bool)×(Fin n→ℝ))→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin n)) z,F (z.1 ∘ e,z.2 ∘ e)=F z) :
    (∫⁻ x,∫⁻ s,F (s,arrivals n r x) ∂signProduct n w ∂product n 1)=
      ∫⁻ x,∫⁻ s,F (s,x) ∂signProduct n w ∂product n r := by
  let _ := signLaw_probability hw
  let _ : IsProbabilityMeasure (signProduct n w) := by unfold signProduct; infer_instance
  let G (x : Fin n→ℝ) := ∫⁻ s,F (s,x) ∂signProduct n w
  have hG : Measurable G := hF.lintegral_prod_left'
  have hperm (e : Equiv.Perm (Fin n)) (x : Fin n→ℝ) : G (x ∘ e)=G x := by
    have hmp : MeasurePreserving (fun s : Fin n→Bool ↦ s ∘ e) (signProduct n w) (signProduct n w) := by
      have h := measurePreserving_piCongrLeft (fun _ : Fin n ↦ signLaw w) e.symm
      convert h using 1
      ext s i
      simp [MeasurableEquiv.piCongrLeft,Equiv.piCongrLeft]
      all_goals rfl
    unfold G
    have hm : AEMeasurable (fun s : Fin n→Bool ↦ F (s,x ∘ e)) (signProduct n w) :=
      (hF.comp (measurable_id.prodMk measurable_const)).aemeasurable
    rw [← hmp.lintegral_comp' hm]
    apply lintegral_congr
    intro s
    exact hsym e (s,x)
  exact arrivals_lintegral n hr G hG hperm

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def sampleMarked {a b : ℝ} (c : ℝ) (s : IIDSample P (uniformLaw a b)) (n : ℕ) (ω : Ω) :
    (Fin n→Bool)×(Fin n→ℝ) :=
  (fun i ↦ (signedMark a c b n (s.obs i ω)).1,fun i ↦ (signedMark a c b n (s.obs i ω)).2)

theorem sampleMarked_measurable {a b : ℝ} (c : ℝ) (s : IIDSample P (uniformLaw a b)) (n : ℕ) :
    AEMeasurable (sampleMarked c s n) P := by
  exact (AEMeasurable.of_eval fun i : Fin n ↦ measurable_fst.comp_aemeasurable
    ((signedMark_measurable a c b n).comp_aemeasurable (s.law i).aemeasurable)).prodMk
    (AEMeasurable.of_eval fun i : Fin n ↦ measurable_snd.comp_aemeasurable
      ((signedMark_measurable a c b n).comp_aemeasurable (s.law i).aemeasurable))

/-- The physical sample gives iid marked exponentials. The sample
vector law is a product of the sign-vector and mark-vector laws. -/
theorem sampleMarked_law {a c b : ℝ} (hac : a<c) (hcb : c<b)
    (s : IIDSample P (uniformLaw a b)) {n : ℕ} (hn : 0<n) :
    P.map (sampleMarked c s n)=
      (signProduct n ((c-a)/(b-a))).prod (product n (1/(n:ℝ))) := by
  let w := (c-a)/(b-a)
  have hw : w∈Icc (0:ℝ) 1 := ⟨div_nonneg (sub_nonneg.mpr hac.le) (sub_nonneg.mpr (hac.trans hcb).le),
    (div_le_one (sub_pos.mpr (hac.trans hcb))).2 (by linarith)⟩
  let _ := signLaw_probability hw
  let _ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (Nat.cast_pos.mpr hn))
  let f := signedMark a c b n
  have hf := signedMark_measurable a c b n
  let X (i : Fin n) (ω : Ω) := f (s.obs i ω)
  have hX (i : Fin n) : AEMeasurable (X i) P := hf.comp_aemeasurable (s.law i).aemeasurable
  have hind : iIndepFun X P := (s.independent.precomp (Fin.val_injective (n:=n))).comp
    (fun _ : Fin n ↦ f) (fun _ ↦ hf)
  have hL (i : Fin n) : P.map (X i)=(signLaw w).prod (expMeasure (1/(n:ℝ))) := by
    change P.map (f ∘ s.obs i.val)=_
    rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable (s.law i).aemeasurable,
      (s.law i).map_eq,signedMark_law hac hcb (Nat.cast_pos.mpr hn)]
  have he := (iIndepFun_iff_map_fun_eq_pi_map hX).1 hind
  simp_rw [hL] at he
  let E := MeasurableEquiv.arrowProdEquivProdArrow Bool ℝ (Fin n)
  have hE := measurePreserving_arrowProdEquivProdArrow Bool ℝ (Fin n)
    (fun _ ↦ signLaw w) (fun _ ↦ expMeasure (1/(n:ℝ)))
  change P.map (E ∘ (fun ω i ↦ X i ω))=_
  rw [← AEMeasurable.map_map_of_aemeasurable E.measurable.aemeasurable (AEMeasurable.of_eval hX),
    he,hE.map_eq]
  rfl

#print axioms marked_arrivals_lintegral
#print axioms sampleMarked_law
end Asymptotics.Twopiece4MarkedRace
