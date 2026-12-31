module

public import Asymptotics.Families.FKMLUniformSingle
public import Asymptotics.Families.TukeyAliasScore
import all Asymptotics.Families.FKMLUniform
import all Asymptotics.Families.FKMLUniformSelection
import all Asymptotics.Families.TukeyUniformShapeScore
import all Asymptotics.Families.FKMLUniformSingle
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint law for the two centered FKML boundary fits

Both constrained maxima are evaluated on the same data. The score
for decreasing the two shapes together at fixed endpoints is the
ordinary symmetric Tukey score.

## Deviations
Location is held at uniform truth. These are the two boundary profiles
and the common score. Interior maximization is separate.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {m S : ℝ} (y : IIDSample P (Strong.law (param m S)))

open TukeyLambdaRegular

def common (m S : ℝ) := Alias.score ∘ coord false m S

theorem common_eq (m S x : ℝ) :
    common m S x = 1 + (log (coord false m S x) + log (1 - coord false m S x)) / 2 := by
  simp [common,Alias.score,TukeyUniformShapeScore.shapeScore,add_comm]

private theorem unit_map (m : ℝ) (hs : 0 < S) :
    (uniformLaw (m-S) (m+S)).map (coord false m S) = uniformLaw 0 1 := by
  have h : 0 < 2*S := by positivity
  have hm : Measurable (coord false m S) := by
    unfold coord orient; simp only [Bool.false_eq_true,ite_false]; fun_prop
  have hv : (volume : Measure ℝ).map (coord false m S) = ENNReal.ofReal (2*S) • volume := by
    rw [show coord false m S = (fun x : ℝ ↦ x/(2*S)) ∘ (fun x ↦ x - (m-S)) by
      funext x; simp [coord,orient]; ring_nf]
    rw [← Measure.map_map (by fun_prop) (by fun_prop),
      (measurePreserving_sub_right volume (m-S)).map_eq]
    simp_rw [div_eq_mul_inv]
    rw [Real.map_volume_mul_right (inv_ne_zero h.ne'),inv_inv,abs_of_pos h]
  have hi : coord false m S ⁻¹' Ioo 0 1 = Ioo (m-S) (m+S) := by
    ext x
    simp only [mem_preimage,coord,orient,Bool.false_eq_true,ite_false,mem_Ioo,
      div_lt_iff₀ h,lt_div_iff₀ h]
    constructor <;> rintro ⟨hl,hr⟩ <;> constructor <;> linarith
  rw [uniformLaw,uniformLaw,Measure.map_smul _ hm.aemeasurable,← hi,
    ← Measure.restrict_map hm measurableSet_Ioo,
    hv,Measure.restrict_smul,smul_smul,show m+S-(m-S)=2*S by ring,
    ENNReal.inv_mul_cancel (by simp [hs]) ENNReal.ofReal_ne_top]
  simp

def inputs (n : ℕ) (w : Ω) := (spacing y n w, normalizedScore y (common m S) n w)

def source (S : ℝ) :=
  let μ := expMeasure (1/(2*S))
  (μ.prod μ).prod Alias.normal

theorem source_prob (hs : 0 < S) : IsProbabilityMeasure (source S) := by
  let := isProbabilityMeasure_expMeasure (one_div_pos.mpr (show 0 < 2*S by positivity))
  unfold source
  infer_instance

theorem inputs_limit (hs : 0 < S) :
    let := source_prob hs
    TendstoInDistribution (inputs y) atTop id (fun _ ↦ P) (source S) := by
  suffices ∀ {ν : Measure ℝ} (s : IIDSample P ν), ν = uniformLaw (m-S) (m+S) →
      let := source_prob hs
      TendstoInDistribution (fun (n : ℕ) w ↦
        (((n:ℝ)*(sampleMin s n w-(m-S)),(n:ℝ)*(m+S-sampleMax s n w)),
          normalizedScore s (common m S) n w)) atTop id (fun _ ↦ P) (source S) from
    this y (law_eq m hs)
  intro ν s he
  subst ν
  have hm : Measurable (coord false m S) := by
    unfold coord orient; simp only [Bool.false_eq_true,ite_false]; fun_prop
  let g := coord false m S
  let u : IIDSample P (uniformLaw 0 1) :=
    { obs := fun i ↦ g ∘ s.obs i
      independent := s.independent.comp (fun _ ↦ g) (fun _ ↦ hm)
      law := fun i ↦ (show HasLaw g (uniformLaw 0 1) (uniformLaw (m-S) (m+S)) from
        ⟨hm.aemeasurable,unit_map m hs⟩).comp (s.law i) }
  have hi : MemLp (common m S) 2 (uniformLaw (m-S) (m+S)) :=
    (show HasLaw g (uniformLaw 0 1) (uniformLaw (m-S) (m+S)) from
      ⟨hm.aemeasurable,unit_map m hs⟩).memLp_comp Alias.moments.1
  have hc : TendstoInDistribution (normalizedScore s (common m S)) atTop id
      (fun _ ↦ P) Alias.normal := Alias.clt u
  have h := uniform_joint_score (show m-S < m+S by linarith) s
    (Alias.score_measurable.comp hm) hi hc
  simpa only [source,common,show m+S-(m-S)=2*S by ring] using h

def BoundaryFits (q : Bool → ℕ → Ω → Chart) : Prop :=
  ∀ b, ∀ᵐ w ∂P, ∀ᶠ n in atTop, q b n w ∈ single b m ∧
    IsMaxOn (extendedTotal y logE n w) (single b m) (q b n w)

def paired (q : Bool → ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (inputs y n w,report y false (q false) n w,report y true (q true) n w)

def pairedLimit (S : ℝ) (z : (ℝ × ℝ) × ℝ) :=
  (z,singleLimit false S z.1,singleLimit true S z.1)

theorem paired_law (hs : 0 < S) {q : Bool → ℕ → Ω → Chart}
    (hm : ∀ b n, Measurable (q b n)) (hf : BoundaryFits y q) :
    let := source_prob hs
    TendstoInDistribution (paired y q) atTop (pairedLimit S) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  have hx := inputs_limit y hs
  have ha (n) : AEMeasurable (paired y q n) P :=
    (hx.forall_aemeasurable n).prodMk ((report_meas y false _ (hm false) n).prodMk
      (report_meas y true _ (hm true) n))
  let X := fun n ↦ (hx.forall_aemeasurable n).mk (inputs y n)
  let Y := fun n ↦ (ha n).mk (paired y q n)
  have hx' := hx.congr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk) (ae_of_all _ fun _ ↦ rfl)
  have hc : Continuous (pairedLimit S) := by
    have h1 := pick_cont true
    have h2 := pick_cont false
    unfold pairedLimit singleLimit
    simp only [Bool.not_true,Bool.not_false]
    fun_prop
  have h : TendstoInDistribution Y atTop (pairedLimit S ∘ id) (fun _ ↦ P) (source S) := by
    refine limit_of_pathwise_subsequences hc hx'
      (fun n ↦ (hx.forall_aemeasurable n).measurable_mk) (fun n ↦ (ha n).measurable_mk) ?_
    filter_upwards [path y false hs _ (hf false),path y true hs _ (hf true),
      ae_all_iff.mpr (fun n ↦ (hx.forall_aemeasurable n).ae_eq_mk),
      ae_all_iff.mpr (fun n ↦ (ha n).ae_eq_mk)] with w hl hr hX hY N hn e he
    have hz : Tendsto (fun j ↦ inputs y (N j) w) atTop (𝓝 e) :=
      he.congr fun j ↦ (hX _).symm
    have hv : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e.1) :=
      (continuous_fst.tendsto _).comp hz
    exact (hz.prodMk_nhds ((hl N hn _ hv).prodMk_nhds (hr N hn _ hv))).congr fun j ↦ hY _
  exact h.congr (fun n ↦ (ha n).ae_eq_mk.symm) (ae_of_all _ fun _ ↦ rfl)

theorem exists_pair (hs : 0 < S) :
    ∃ q : Bool → ℕ → Ω → Chart, (∀ b n, Measurable (q b n)) ∧ BoundaryFits y q := by
  choose a ha _ using fun b ↦ exists_single_mle y b hs
  refine ⟨fun b ↦ (a b).estimate,fun b ↦ (a b).measurable_estimate,?_⟩
  intro b
  filter_upwards [ha b] with w hw
  exact (eventually_ge_atTop 3).mono fun _ hn ↦ hw _ hn

def profile (q : Bool → ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  let l := (report y false (q false) n w).2.2.2
  let r := (report y true (q true) n w).2.2.2
  (normalizedScore y (common m S) n w,l-r,max l r)

def profileLimit (S : ℝ) (z : (ℝ × ℝ) × ℝ) :=
  (z.2,(z.1.2-z.1.1)/S,(z.1.1+z.1.2)/S)

theorem profile_law (hs : 0 < S) {q : Bool → ℕ → Ω → Chart}
    (hm : ∀ b n, Measurable (q b n)) (hf : BoundaryFits y q) :
    let := source_prob hs
    TendstoInDistribution (profile y q) atTop (profileLimit S) (fun _ ↦ P) (source S) := by
  let := source_prob hs
  let F : ((ℝ×ℝ)×ℝ) × (ℝ×ℝ×ℝ×ℝ) × (ℝ×ℝ×ℝ×ℝ) → ℝ×ℝ×ℝ :=
    fun z ↦ (z.1.2,z.2.1.2.2.2-z.2.2.2.2.2,max z.2.1.2.2.2 z.2.2.2.2.2)
  have h := (paired_law y hs hm hf).continuous_comp (g := F) (by unfold F; fun_prop)
  refine h.congr (fun _ ↦ ae_of_all _ fun _ ↦ rfl) (ae_of_all _ fun z ↦ ?_)
  simp only [Function.comp_apply, pairedLimit, singleLimit, pick, Bool.not_false, ite_true,
    ite_false, Bool.false_eq_true, Bool.not_true, min_comm z.1.2 z.1.1, profileLimit,
    Prod.mk.injEq, true_and, F]
  rcases le_total z.1.1 z.1.2 with hl|hr
  · rw [min_eq_left hl,max_eq_left (div_le_div_of_nonneg_right (by linarith) hs.le)]
    constructor <;> ring
  · rw [min_eq_right hr,max_eq_right (div_le_div_of_nonneg_right (by linarith) hs.le)]
    constructor <;> ring

def margin (b : Bool) (x : ℝ) := if b then -x else x

/-- A strict win for the fit freeing side b forces every full centered
maximizer to move that shape off its upper boundary. -/
theorem exclude_loser (hs : 0 < S) {q : Bool → ℕ → Ω → Chart} (hf : BoundaryFits y q) (b : Bool) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, 0 < margin b (profile y q n w).2.1 →
      ∀ p ∈ centered m (fun _ ↦ true),
        IsMaxOn (extendedTotal y logE n w) (centered m (fun _ ↦ true)) p → shape b p < 1 := by
  filter_upwards [regular_sample y b hs,hf b,hf (!b)] with w hx hb ho
  filter_upwards [hb,ho] with n h k hw p hp hmax
  have hu : shape b p ≤ 1 := by
    cases b
    · exact hp.1.2.1.2
    · exact hp.1.2.2.2
  by_contra! he
  have hpin : p ∈ single (!b) m := by
    refine ⟨hp.1,hp.2.1,?_⟩
    cases b <;> simpa [shape,mask,allowed] using hu.antisymm he
  have ht : param m S ∈ single b m := by
    refine ⟨mem m hs,⟨rfl,trivial⟩,?_⟩
    cases b <;> simp [mask,allowed,param]
  have hpos := (compare_gain y (S:=S) h.1 h.2 ht (fun i ↦
    (pos hs).mpr ⟨(hx.1 i).1.le,(hx.1 i).2.le⟩)).1
  have hi : q b n w ∈ centered m (fun _ ↦ true) :=
    ⟨h.1.1,h.1.2.1,trivial,trivial⟩
  have heq : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  have hsub : centered m (fun _ ↦ true) ⊆ domain := inter_subset_left
  rw [heq,max_log_iff hsub hp] at hmax
  have h1 := isMaxOn_iff.mp hmax _ hi
  have h2 := k.2
  rw [heq,max_log_iff (show single (!b) m ⊆ domain from inter_subset_left) k.1] at h2
  have hg : gain y S n w (q b n w) ≤ gain y S n w (q (!b) n w) :=
    add_le_add_left (log_le_log (Finset.prod_pos fun i _ ↦ hpos i)
      (h1.trans (isMaxOn_iff.mp h2 _ hpin))) _
  have hsafe : safe (q b n w) = q b n w := ite_eq_left h.1.1
  have ksafe : safe (q (!b) n w) = q (!b) n w := ite_eq_left k.1.1
  cases b <;> simp only [Bool.not_true,Bool.not_false] at ksafe hg <;>
    simp [margin,profile,report,hsafe,ksafe] at hw <;> linarith

private def testWin (b neg : Bool) (v : ℝ × ℝ × ℝ) :=
  if neg then min (margin b v.2.1) (-v.1) else margin b v.2.1

/-- Strict comparison, optionally intersected with negative common score. -/
theorem win_probability (hs : 0 < S) {q : Bool → ℕ → Ω → Chart}
    (hm : ∀ b n, Measurable (q b n)) (hf : BoundaryFits y q) (b neg : Bool) :
    Tendsto (fun n ↦ P {w | 0 < margin b (profile y q n w).2.1 ∧
      (neg = true → normalizedScore y (common m S) n w < 0)}) atTop
      (𝓝 (if neg then 1/4 else 1/2)) := by
  let := source_prob hs
  let μ := expMeasure (1/(2*S))
  let : IsProbabilityMeasure μ := isProbabilityMeasure_expMeasure (one_div_pos.mpr (by positivity))
  let : NullSingletonClass μ := by unfold μ expMeasure gammaMeasure; infer_instance
  have hc : Continuous (testWin b neg) := by
    unfold testWin margin
    cases b <;> cases neg <;> simp only [Bool.false_eq_true,ite_false,ite_true] <;> fun_prop
  have h := (profile_law y hs hm hf).continuous_comp hc
  let Z := testWin b neg ∘ profileLimit S
  have hn : ∀ᵐ z ∂source S, Z z ≠ 0 := by
    have ha : ∀ᵐ x ∂Alias.normal, x ≠ 0 := by simp [ae_iff]
    change ∀ᵐ z ∂(μ.prod μ).prod Alias.normal, _
    filter_upwards [Measure.quasiMeasurePreserving_fst.ae (off_diag μ),
      Measure.quasiMeasurePreserving_snd.ae ha] with z hd hg
    cases b <;> cases neg <;>
      simp [Z,testWin,profileLimit,margin,min_def,sub_ne_zero.mpr (Ne.symm hd),hs.ne'] <;>
      split <;> simp [hg,sub_ne_zero.mpr (Ne.symm hd),hs.ne']
  have hz : (source S).map Z (frontier (Ioi 0)) = 0 := by
    rw [frontier_Ioi,Measure.map_apply_of_aemeasurable
      h.aemeasurable_limit (measurableSet_singleton _)]
    change source S {z | Z z = 0} = 0
    simpa [ae_iff] using hn
  have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' h.tendsto hz
  change Tendsto (fun n ↦ (P.map (testWin b neg ∘ profile y q n)) (Ioi 0)) atTop
    (𝓝 ((source S).map Z (Ioi 0))) at ht
  rw [Measure.map_apply_of_aemeasurable h.aemeasurable_limit measurableSet_Ioi] at ht
  let A := {e : ℝ × ℝ | 0 < margin b ((e.2-e.1)/S)}
  let B := {x : ℝ | neg = true → x < 0}
  have hA : (μ.prod μ) A = 1/2 := by
    have he : (μ.prod μ) {z | event (fun j ↦ j != b) z} = 1/2 := by
      cases b <;> simp [event_prob]
    rw [← he]
    apply measure_congr
    filter_upwards [off_diag μ] with e hd
    cases b <;> simp [A,margin,event,lt_div_iff₀ hs,div_lt_iff₀ hs]; grind
  have hB : Alias.normal B = if neg then 1/2 else 1 := by
    cases neg
    · simp [B]
    · have he : Alias.normal (Iic 0) = 1/2 :=
        Face.gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr Alias.info_pos).ne'
      simp only [ite_true,← he]
      apply measure_congr
      have ha : ∀ᵐ x ∂Alias.normal, x ≠ 0 := by simp [ae_iff]
      filter_upwards [ha] with x hx
      simp [B,le_iff_lt_or_eq,hx]
  rw [show Z ⁻¹' Ioi 0 = A ×ˢ B by
        ext z; cases neg <;> simp [Z,testWin,profileLimit,A,B],
      show source S = (μ.prod μ).prod Alias.normal from rfl,
      Measure.prod_prod,hA,hB] at ht
  have he : (1/2 : ENNReal) * (if neg then 1/2 else 1) = if neg then 1/4 else 1/2 := by
    cases neg
    · simp
    · apply (ENNReal.toReal_eq_toReal_iff' (by finiteness) (by simp)).mp
      norm_num [ENNReal.toReal_mul,ENNReal.toReal_div]
  rw [he] at ht
  refine ht.congr fun n ↦ ?_
  rw [Measure.map_apply_of_aemeasurable (h.forall_aemeasurable n) measurableSet_Ioi]
  congr 1
  ext w
  cases neg <;> simp [testWin,profile]

end Asymptotics.FKMLGlobal.Uniform
