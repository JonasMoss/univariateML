module

public import Asymptotics.Basic.Limit
import Mathlib.Topology.MetricSpace.ProperSpace
import Mathlib.Topology.MetricSpace.Thickening
import Mathlib.MeasureTheory.Constructions.BorelSpace.Metric
import Mathlib.Topology.Maps.Proper.Basic

set_option linter.style.header false
public section
open Set Filter Topology Metric MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.RateupMeshTransfer

variable {E : Type*} [NormedAddCommGroup E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]

/-- Scores that admit a minimizing point in a compact test window. -/
def scores (C K : Set E) (F : E→E→ℝ) : Set E :=
  {z | ∃ h∈K, ∀ y∈C,F z h≤F z y}

theorem scores_closed {C K : Set E} (hK : IsCompact K) {F : E→E→ℝ}
    (hF : Continuous fun w : E×E ↦ F w.1 w.2) : IsClosed (scores C K F) := by
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  let B : Set (E×K) := ⋂ y : C,{zh | F zh.1 zh.2≤F zh.1 y}
  have hB : IsClosed B := isClosed_iInter fun y ↦ isClosed_le
    (hF.comp (continuous_fst.prodMk (continuous_subtype_val.comp continuous_snd)))
    (hF.comp (continuous_fst.prodMk continuous_const))
  have he : scores C K F=Prod.fst '' B := by
    ext z
    constructor
    · rintro ⟨t,ht,hm⟩
      exact ⟨(z,⟨t,ht⟩),mem_iInter.mpr fun y ↦ hm y y.property,rfl⟩
    · rintro ⟨⟨_,t⟩,ht,rfl⟩
      exact ⟨t,t.property,fun y hy ↦ mem_iInter.mp ht ⟨y,hy⟩⟩
  rw [he]
  exact isClosedMap_fst_of_compactSpace B hB

/-- Uniform finite-competitor separation on bounded windows.
An open neighborhood of the limiting optimal-score set contains all
sufficiently accurate local grid minimizers in the test window. -/
theorem mesh_separation {C K : Set E} (hK : IsCompact K)
    {F : E→E→ℝ} (hF : Continuous fun w : E×E ↦ F w.1 w.2)
    (D : ℕ→Set E)
    (hrecover : ∀ y∈C,∀ ε>0,∀ᶠ n in atTop,∃ v∈D n,dist v y<ε)
    (R : ℝ) {U : Set E} (hU : IsOpen U) (hAU : scores C K F⊆U) :
    ∃ S>0,∃ ε>0,∀ᶠ n in atTop,∀ z : E, ‖z‖≤R → ∀ h∈K,
      (∀ v∈D n, ‖v‖≤S → F z h≤F z v+ε) → z∈U := by
  classical
  let B : Set (E×E) := (closedBall 0 R ∩ Uᶜ) ×ˢ K
  have hB : IsCompact B := ((isCompact_closedBall 0 R).inter_right hU.isClosed_compl).prod hK
  let W (y : C×{e : ℝ // 0<e}) : Set (E×E) :=
    {zh | F zh.1 y.1+y.2 < F zh.1 zh.2}
  have hW (y : C×{e : ℝ // 0<e}) : IsOpen (W y) :=
    isOpen_lt ((hF.comp (continuous_fst.prodMk continuous_const)).add continuous_const) hF
  have hcover : B⊆⋃ y,W y := by
    intro zh hzh
    have hn : zh.1∉scores C K F := fun h ↦ hzh.1.2 (hAU h)
    have hbad : ∃ y∈C,F zh.1 y<F zh.1 zh.2 := by
      by_contra! H
      exact hn ⟨zh.2,hzh.2,H⟩
    obtain ⟨y,hy,hh⟩ := hbad
    let e := (F zh.1 zh.2-F zh.1 y)/2
    have he : 0<e := by dsimp [e]; linarith
    exact mem_iUnion.mpr ⟨(⟨y,hy⟩,⟨e,he⟩),by change F zh.1 y+e<F zh.1 zh.2; dsimp [e]; linarith⟩
  obtain ⟨J,hJ⟩ := hB.elim_finite_subcover W hW hcover
  -- Uniform continuity in the second argument for each of the finitely
  -- many recovered competitors, on the compact score ball.
  have htrial (j : C×{e : ℝ // 0<e}) :
      ∃ δ>0, δ≤1 ∧ ∀ z∈closedBall (0:E) R,∀ v : E,dist v j.1<δ →
        |F z v-F z j.1|<j.2/2 := by
    have huc := ((isCompact_closedBall (0:E) R).prod (isCompact_closedBall (j.1:E) 1)).uniformContinuousOn_of_continuous
      hF.continuousOn
    obtain ⟨δ,hδ,hrel⟩ := Metric.uniformContinuousOn_iff.mp huc (j.2/2) (half_pos j.2.property)
    refine ⟨min δ 1,lt_min hδ zero_lt_one,min_le_right _ _,fun z hz v hv ↦ ?_⟩
    have hv' : v∈closedBall (j.1:E) 1 := (hv.trans_le (min_le_right _ _)).le
    have H := hrel (x:=(z,v)) ⟨hz,hv'⟩ (y:=(z,(j.1:E))) ⟨hz,mem_closedBall_self zero_le_one⟩
      (by rw [Prod.dist_eq,dist_self,max_lt_iff]; exact ⟨hδ,hv.trans_le (min_le_left _ _)⟩)
    rwa [Real.dist_eq] at H
  choose δ hδ hδ1 hrel using htrial
  let S := 2+∑ j∈J, ‖(j.1:E)‖
  have hS : 0<S := by dsimp [S]; positivity
  let ε := 1/((∑ j∈J, (2/(j.2:ℝ)))+1)
  have hε : 0<ε := by
    unfold ε
    apply one_div_pos.mpr
    exact add_pos_of_nonneg_of_pos (Finset.sum_nonneg fun j _ ↦ div_nonneg (by norm_num) j.2.property.le) zero_lt_one
  refine ⟨S,hS,ε,hε,?_⟩
  have hevent : ∀ᶠ n in atTop,∀ j∈J,∃ v∈D n,dist v j.1<δ j :=
    (eventually_all_finset J).mpr (fun j _ ↦ hrecover j.1 j.1.property _ (hδ j))
  filter_upwards [hevent] with n hn z hz h hh hfit
  by_contra hnot
  obtain ⟨j,hj,hjw⟩ := mem_iUnion₂.mp (hJ (show (z,h)∈B from ⟨⟨by simpa using hz,hnot⟩,hh⟩))
  obtain ⟨v,hv,hvd⟩ := hn j hj
  have hvnorm : ‖v‖≤S := by
    have H := norm_le_of_mem_closedBall (show v∈closedBall (j.1:E) 1 from (hvd.trans_le (hδ1 j)).le)
    have hjnorm := Finset.single_le_sum (f:=fun j : C×{e : ℝ // 0<e} ↦ ‖(j.1:E)‖)
      (fun i _ ↦ norm_nonneg _) hj
    dsimp [S]
    linarith
  have heps : ε≤(j.2:ℝ)/2 := by
    have H := Finset.single_le_sum (f:=fun j : C×{e : ℝ // 0<e} ↦ 2/(j.2:ℝ))
      (fun i _ ↦ div_nonneg (by norm_num) i.2.property.le) hj
    unfold ε
    rw [div_le_iff₀ (by exact add_pos_of_nonneg_of_pos (Finset.sum_nonneg fun j _ ↦ div_nonneg (by norm_num) j.2.property.le) zero_lt_one)]
    have HH := mul_le_mul_of_nonneg_left H (half_pos j.2.property).le
    have heq : (j.2:ℝ)/2*(2/(j.2:ℝ))=1 := by field_simp [j.2.property.ne']
    rw [heq] at HH
    linarith [j.2.property]
  have H := hfit v hv hvnorm
  have H' := abs_lt.mp (hrel j z (by simpa using hz) v hvd)
  change F z j.1+j.2<F z h at hjw
  linarith

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {Q : Measure E} [IsProbabilityMeasure Q]

/-- Stochastic argmin transfer for nonconvex varying grids. The
likelihood comparison is required only on fixed bounded windows. -/
theorem mesh_limit {C : Set E} (hC : IsClosed C)
    (D : ℕ→Set E) (hD : ∀ᶠ n in atTop,D n⊆C)
    (hrecover : ∀ y∈C,∀ ε>0,∀ᶠ n in atTop,∃ v∈D n,dist v y<ε)
    {F : E→E→ℝ} (hF : Continuous fun w : E×E ↦ F w.1 w.2)
    (Z X : ℕ→Ω→E) (hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) Q)
    (hX : ∀ n,AEMeasurable (X n) P) (htight : BoundedInProbability P X)
    (hfit : ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(X n w∈D n ∧
      ∀ v∈D n,‖v‖≤S → F (Z n w) (X n w)≤F (Z n w) v+ε)}) atTop (𝓝 0))
    (b : E→E) (hb : Measurable b)
    (hu : ∀ᵐ z ∂Q,∀ x∈C,(∀ y∈C,F z x≤F z y) → x=b z) :
    TendstoInDistribution X atTop b (fun _ ↦ P) Q := by
  refine ⟨hX,hb.aemeasurable,?_⟩
  apply tendsto_of_forall_isClosed_limsup_le'
  intro B hB
  apply ENNReal.le_of_forall_pos_le_add
  intro η hη _
  let η' : ℝ≥0∞ := (η:ℝ≥0∞)/3
  have hη' : 0<η' := ENNReal.div_pos (by exact_mod_cast hη.ne') (by norm_num)
  obtain ⟨R₁,hR₁,hRt₁⟩ := htight η' hη'
  obtain ⟨R₂,hR₂,hRt₂⟩ := boundedInProbability_of_limit hZ η' hη'
  let R := max R₁ R₂
  let K := (C∩B)∩closedBall (0:E) R
  have hK : IsCompact K := (isCompact_closedBall 0 R).of_isClosed_subset
    ((hC.inter hB).inter isClosed_closedBall) inter_subset_right
  let A := scores C K F
  have hA : IsClosed A := scores_closed hK hF
  have hlim : Q A≤(Q.map b) B := by
    rw [Measure.map_apply hb hB.measurableSet]
    apply measure_mono_ae
    filter_upwards [hu] with z hz
    rintro ⟨x,hx,hmin⟩
    change b z∈B
    rw [← hz x hx.1.1 hmin]
    exact hx.1.2
  have hclose := tendsto_measure_cthickening_of_isClosed (μ:=Q) (s:=A) ⟨1,one_pos,measure_ne_top _ _⟩ hA
  have hQA : Q A<Q A+η' := ENNReal.lt_add_right (measure_ne_top _ _) hη'.ne'
  have hE : ∀ᶠ δ : ℝ in 𝓝[>] 0, Q (cthickening δ A)<Q A+η' :=
    (hclose.mono_left nhdsWithin_le_nhds).eventually (Iio_mem_nhds hQA)
  obtain ⟨δ,hδQ,hδ⟩ := (hE.and self_mem_nhdsWithin).exists
  let U := thickening δ A
  obtain ⟨S,hS,ε,hε,hsep⟩ := mesh_separation hK hF D hrecover R isOpen_thickening
    (self_subset_thickening hδ A)
  let Ebad (n : ℕ) := {w | ¬(X n w∈D n ∧
       ∀ v∈D n,‖v‖≤S → F (Z n w) (X n w)≤F (Z n w) v+ε)}
  have hineq : ∀ᶠ n in atTop,(P.map (X n)) B≤
      (P.map (Z n)) (cthickening δ A)+2*η'+P (Ebad n) := by
    filter_upwards [hRt₁,hRt₂,hD,hsep] with n hx hz hd hs
    rw [Measure.map_apply_of_aemeasurable (hX n) hB.measurableSet,
      Measure.map_apply_of_aemeasurable (hZ.forall_aemeasurable n) isClosed_cthickening.measurableSet]
    have hevent : (X n) ⁻¹' B⊆((Z n) ⁻¹' (cthickening δ A) ∪ {w | R₁<‖X n w‖}) ∪
      {w | R₂<‖Z n w‖} ∪ Ebad n := by
      intro w hw
      by_contra hn
      simp only [mem_union,mem_preimage,mem_setOf_eq,not_or,not_lt] at hn
      have hf := not_not.mp hn.2
      have hfit' : X n w∈D n ∧ ∀ v∈D n,‖v‖≤S → F (Z n w) (X n w)≤F (Z n w) v+ε := hf
      have hK' : X n w∈K := ⟨⟨hd hfit'.1,hw⟩,by simpa [R] using hn.1.1.2.trans (le_max_left R₁ R₂)⟩
      have H := hs (Z n w) (hn.1.2.trans (le_max_right R₁ R₂)) (X n w) hK' hfit'.2
      exact hn.1.1.1 (thickening_subset_cthickening δ A H)
    refine (measure_mono hevent).trans ?_
    calc
      _ ≤ P (((Z n) ⁻¹' (cthickening δ A) ∪ {w | R₁<‖X n w‖}) ∪
        {w | R₂<‖Z n w‖})+P (Ebad n) := measure_union_le _ _
      _ ≤ (P ((Z n) ⁻¹' (cthickening δ A))+P {w | R₁<‖X n w‖}+P {w | R₂<‖Z n w‖})+P (Ebad n) := by
        gcongr
        exact (measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _)
      _ ≤ _ := by rw [two_mul,← add_assoc]; gcongr
  have hl := limsup_le_limsup (f:=atTop) hineq
  change _≤limsup ((fun n ↦ (P.map (Z n)) (cthickening δ A)+2*η')+(fun n ↦ P (Ebad n))) atTop at hl
  rw [ENNReal.limsup_add_of_right_tendsto_zero (hfit S hS ε hε)] at hl
  change _≤limsup (fun n ↦ (P.map (Z n)) (cthickening δ A)+2*η') atTop at hl
  rw [limsup_add_const _ _ _ (by isBoundedDefault) (by isBoundedDefault)] at hl
  have hZ' := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto hZ.tendsto (isClosed_cthickening (δ:=δ) (E:=A))
  simp only [ProbabilityMeasure.coe_mk,Measure.map_id] at hZ'
  refine hl.trans ((add_le_add_left hZ' _).trans ?_)
  have hQ := (hδQ.le.trans (add_le_add_left hlim η'))
  calc
    _≤((Q.map b) B+η')+2*η' := add_le_add_left hQ _
    _=(Q.map b) B+(η:ℝ≥0∞) := by
      unfold η'
      rw [add_assoc,← one_add_mul,show (1:ℝ≥0∞)+2=3 by norm_num,mul_comm,ENNReal.div_mul_cancel]
      · norm_num
      · norm_num

end Asymptotics.RateupMeshTransfer
end
