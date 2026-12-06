module
public import Asymptotics.Families.HalfStudentBothHeldRegret

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Metric
open scoped ENNReal
namespace Asymptotics.HalfStudentHeldBulkSmall
open HalfStudentNormalHeldGeometry (mean H₀ meanWidth meanWidth_eq h_pos)
open HalfStudentNormalConfine HalfStudentNormalBulk HalfStudentNormalApprox HalfStudentNormalComparison
open TwoPieceStudentRegular (V halfOrdExt halfOrdExt_zero halfOrdExt_derivative)

noncomputable def uChart (b : ℝ) (p : ℝ×ℝ×ℝ) :=
  b^2/(meanWidth b p.1 p.2.1 p.2.2)^2-1

theorem width_zero {b : ℝ} (hb : 0<b) : meanWidth b 0 0 0=b := by
  unfold meanWidth
  rw [halfOrdExt_zero]
  change 0+(b*H₀-0)/H₀=b
  field_simp [HalfStudentNormalHeldGeometry.H₀_pos.ne'] <;> ring

theorem uChart_zero {b : ℝ} (hb : 0<b) : uChart b 0=0 := by
  unfold uChart
  change b^2/(meanWidth b 0 0 0)^2-1=0
  rw [width_zero hb]
  field_simp [hb.ne'] <;> ring

theorem uChart_diff {b : ℝ} (hb : 0<b) : DifferentiableAt ℝ (uChart b) 0 := by
  let f : ℝ×ℝ×ℝ→ℝ := fun p ↦ p.2.2
  have hf : DifferentiableAt ℝ f 0 := by unfold f; fun_prop
  have hH : DifferentiableAt ℝ (fun p : ℝ×ℝ×ℝ ↦ halfOrdExt p.2.2) 0 :=
    DifferentiableAt.comp (f:=f) (g:=halfOrdExt) (0:ℝ×ℝ×ℝ) halfOrdExt_derivative.differentiableAt hf
  have ha : DifferentiableAt ℝ (fun p : ℝ×ℝ×ℝ ↦ p.2.1) 0 := by fun_prop
  have hd : DifferentiableAt ℝ (fun p : ℝ×ℝ×ℝ ↦ b*H₀-p.1) 0 := by fun_prop
  have hI := hH.inv (h_pos 0).ne'
  have hw : DifferentiableAt ℝ (fun p : ℝ×ℝ×ℝ ↦ meanWidth b p.1 p.2.1 p.2.2) 0 := by
    have h := ha.add (hd.mul hI)
    convert h using 1
    funext p
    simp [meanWidth,div_eq_mul_inv]
  have hI' := (hw.pow 2).inv (pow_ne_zero _ (show meanWidth b 0 0 0≠0 by rw [width_zero hb]; exact hb.ne'))
  have h := (hI'.const_mul (b^2)).sub (differentiableAt_const 1)
  convert h using 1
  funext p
  simp [uChart,div_eq_mul_inv]

/-- Holding the ordinary mean forces the inverse-square scale
coordinate to inherit the n-rate of the join, missing width, and df. -/
theorem uChart_local_bound {b : ℝ} (hb : 0<b) :
    ∃ δ>0,∃ C>0,∀ q : V,mean q=b*H₀→
      |q 0|<δ→|q 1|<δ→|q 3|<δ→
      |uCoord b q|≤C*max |q 0| (max |q 1| |q 3|) := by
  obtain ⟨C,hC,hCbound⟩ := (uChart_diff hb).isBigO_sub.exists_pos
  obtain ⟨δ,hδ,hδ'⟩ := Metric.mem_nhds_iff.mp hCbound.bound
  refine ⟨δ,hδ,C,hC,fun q hm h0 h1 h3 ↦ ?_⟩
  have hdist : dist (q 0,q 1,q 3) (0:ℝ×ℝ×ℝ)<δ := by
    rw [dist_zero_right,Prod.norm_def,Prod.norm_def,Real.norm_eq_abs,Real.norm_eq_abs,Real.norm_eq_abs]
    exact max_lt h0 (max_lt h1 h3)
  have h := hδ' hdist
  simp only [uChart_zero hb,sub_zero,Prod.norm_def,Real.norm_eq_abs] at h
  have he : uCoord b q=uChart b (q 0,q 1,q 3) := by
    unfold uCoord uChart
    rw [meanWidth_eq hm]
  rw [he]
  exact h

section Sample
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Uniform negligibility of the bulk log likelihood on the n-scale
width/df windows. This is a direct consequence of the already proved
normal-corner bulk LAN, with its actual score CLT. -/
theorem bulk_vanish_window {b B ε : ℝ} (hb : 0<b) (hB : 0<B) (hε : 0<ε)
    (s : IIDSample P (Q b)) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ q : V,0≤q 3 ∧ |(n:ℝ)*uCoord b q|≤B ∧
      |(n:ℝ)*q 3|≤B ∧ ε < |bulkSum s n ω q|}) atTop (𝓝 0) := by
  have hlan := bulk_window hb s (B:=B) (ε:=ε/2) hB (half_pos hε)
  obtain ⟨hX,hY⟩ := bulk_scores_tight hb s
  let Z (n : ℕ) (ω : Ω) := (X s n ω,Y s n ω)
  have hZ : BoundedInProbability P Z := HalfNormalMLE.tight_prod _ _ hX hY
  rw [tendsto_order]
  refine ⟨fun x hx ↦ Eventually.of_forall fun _ ↦ hx.trans_le bot_le,fun η hη ↦ ?_⟩
  have hη2 : 0<η/2 := ENNReal.div_pos hη.ne' (by norm_num)
  obtain ⟨M,hM,hMt⟩ := hZ (η/2) hη2
  let e := min 1 (ε/(20*(M+1)))
  have he : 0<e := lt_min one_pos (div_pos hε (by positivity))
  have hs : Tendsto (fun n : ℕ ↦ sqrt n) atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hMt,hlan.eventually (Iio_mem_nhds hη2),
    hs.eventually (eventually_gt_atTop (max 1 (B/e)))] with n hnM hnL hnS
  let E := {ω | M<‖Z n ω‖}
  let F := {ω | ∃ u t : ℝ,0≤t ∧ |sqrt n*u|≤B ∧ |sqrt n*t|≤B ∧
    ε/2 < |(∑ i∈Finset.range n,bulkLog u t (s.obs i ω/b))-
      quad (X s n ω) (Y s n ω) (sqrt n*u) (sqrt n*t)|}
  have hsub : {ω | ∃ q : V,0≤q 3 ∧ |(n:ℝ)*uCoord b q|≤B ∧
      |(n:ℝ)*q 3|≤B ∧ ε < |bulkSum s n ω q|}⊆E∪F := by
    rintro ω ⟨q,ht,hU,hT,hbad⟩
    by_contra! h
    obtain ⟨he',hf'⟩ := not_or.mp h
    have hscore : |X s n ω|≤M ∧ |Y s n ω|≤M := by
      change ¬M<‖Z n ω‖ at he'
      have hh := le_of_not_gt he'
      change ‖Z n ω‖≤M at hh
      simpa [Z,Prod.norm_def,Real.norm_eq_abs,max_le_iff] using hh
    have hs0 : 0<sqrt (n:ℝ) := by linarith [le_max_left (1:ℝ) (B/e)]
    have hscale (z : ℝ) (hz : |(n:ℝ)*z|≤B) : |sqrt n*z|≤B ∧ |sqrt n*z|≤e := by
      have hh : (n:ℝ)=sqrt n*sqrt n := by rw [← pow_two,sq_sqrt (Nat.cast_nonneg n)]
      rw [hh,mul_assoc,abs_mul,abs_of_pos hs0] at hz
      constructor
      · nlinarith only [hz,abs_nonneg (sqrt n*z),show 1<sqrt (n:ℝ) from (le_max_left _ _).trans_lt hnS,
          mul_nonneg (show 0≤sqrt (n:ℝ)-1 by linarith [le_max_left (1:ℝ) (B/e)]) (abs_nonneg (sqrt n*z))]
      · have h := (div_lt_iff₀ he).mp ((le_max_right _ _).trans_lt hnS)
        by_contra! hh'
        nlinarith [mul_le_mul_of_nonneg_left hh'.le hs0.le]
    obtain ⟨hU1,hU2⟩ := hscale _ hU
    obtain ⟨hT1,hT2⟩ := hscale _ hT
    have herr : |bulkSum s n ω q-quad (X s n ω) (Y s n ω) (sqrt n*uCoord b q) (sqrt n*q 3)|≤ε/2 := by
      by_contra! hh
      exact hf' ⟨_,_,ht,hU1,hT1,hh⟩
    have hquad : |quad (X s n ω) (Y s n ω) (sqrt n*uCoord b q) (sqrt n*q 3)|≤ε/2 := by
      let u := sqrt n*uCoord b q
      let t := sqrt n*q 3
      have hu : |u|≤e := hU2
      have ht' : |t|≤e := hT2
      have he1 : e≤1 := min_le_left _ _
      have he2 : e≤ε/(20*(M+1)) := min_le_right _ _
      have he3 := (le_div_iff₀ (show 0<20*(M+1) by positivity)).mp he2
      have h1 : |u*X s n ω|≤e*M := by rw [abs_mul]; exact mul_le_mul hu hscore.1 (abs_nonneg _) he.le
      have h2 : |t*Y s n ω|≤e*M := by rw [abs_mul]; exact mul_le_mul ht' hscore.2 (abs_nonneg _) he.le
      have h3 : u^2≤e^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg u) hu 2
      have h4 : t^2≤e^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg t) ht' 2
      have h5 : |u*t|≤e^2 := by rw [abs_mul,pow_two]; exact mul_le_mul hu ht' (abs_nonneg _) he.le
      have h6 : e^2≤e := by nlinarith [mul_nonneg he.le (sub_nonneg.mpr he1)]
      change |quad (X s n ω) (Y s n ω) u t|≤_
      unfold quad
      rw [abs_le] at h1 h2 h5 ⊢
      constructor <;> nlinarith [h1.1,h1.2,h2.1,h2.2,h5.1,h5.2,sq_nonneg u,sq_nonneg t]
    have htri := abs_sub_le (bulkSum s n ω q) (quad (X s n ω) (Y s n ω) (sqrt n*uCoord b q) (sqrt n*q 3)) 0
    simp only [sub_zero] at htri
    linarith
  exact ((measure_mono hsub).trans (measure_union_le _ _)).trans_lt
    ((ENNReal.add_lt_add hnM hnL).trans_le (by rw [ENNReal.add_halves]))

end Sample
#print axioms bulk_vanish_window
#print axioms uChart_local_bound
end Asymptotics.HalfStudentHeldBulkSmall
end
