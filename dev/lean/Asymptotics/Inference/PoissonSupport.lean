module

public import Asymptotics.Inference.PoissonTail
import Mathlib.Algebra.Order.Floor.Semifield

set_option linter.style.header false
public section
open Filter Set Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace Asymptotics.Endpoint

private theorem mark_interval_positive {α : ℝ} (hα : 0 < α) (j : ℕ)
    {l r : ℝ} (hl : (j:ℝ) < l) (hlr : l < r) (hr : r ≤ (j:ℝ)+1) :
    0 < expMeasure 1 ((boxLocation α j) ⁻¹' Ioc l r) := by
  let := boxLocationLaw_probability α j
  let Q := boxLocationLaw α j
  have h := measureReal_union (μ := Q) (s₁ := Iic l) (s₂ := Ioc l r)
    (Set.disjoint_left.mpr fun x hx hy ↦ not_lt_of_ge hx hy.1) measurableSet_Ioc
  rw [Iic_union_Ioc_eq_Iic hlr.le] at h
  have h1 := boxLocationLaw_cdf hα j l
  have h2 := boxLocationLaw_cdf hα j r
  rw [ite_eq_right (not_le_of_gt hl),min_eq_left (hlr.le.trans hr)] at h1
  rw [ite_eq_right (not_le_of_gt (hl.trans hlr)),min_eq_left hr] at h2
  change Q.real _ = _ at h1 h2
  rw [h1,h2] at h
  have hp : l^α < r^α := Real.rpow_lt_rpow ((Nat.cast_nonneg j).trans hl.le) hlr hα
  have hd : 0 < (boxMass α j:ℝ) := NNReal.coe_pos.mpr (boxMass_pos hα j)
  have hpos : 0 < Q.real (Ioc l r) := by
    have hh := div_lt_div_of_pos_right (sub_lt_sub_right hp ((j:ℝ)^α)) hd
    linarith
  have hQ : Q = (expMeasure 1).map (boxLocation α j) := rfl
  rw [hQ,Measure.real,Measure.map_apply (measurable_boxLocation α j) measurableSet_Ioc] at hpos
  exact ENNReal.toReal_pos_iff.mp hpos |>.1

/-- Every nonempty open interval has positive Poisson-root probability.
A finite prefix forces opposite score signs, independently of the small tail. -/
theorem poissonRootLaw_full_support {α : ℝ} (hα : 1 < α) (hα2 : α < 2)
    {x y : ℝ} (hxy : x < y) :
    0 < (poissonRootLaw α : Measure ℝ) (Ioo x y) := by
  classical
  let μ := poissonLaw α
  let := poissonLaw_probability α
  let := isProbabilityMeasure_expMeasure (show (0:ℝ)<1 by norm_num)
  have hα0 : 0 < α := by linarith
  have (i : ℕ) : IsProbabilityMeasure (boxLaw α i) := by unfold boxLaw; infer_instance
  obtain ⟨j,hj⟩ := exists_nat_gt (max 0 (-x))
  have hjx : 0 < (j:ℝ)+x := by linarith [le_max_right (0:ℝ) (-x)]
  let δ := min (1/4:ℝ) ((y-x)/4)
  have hδ : 0 < δ := lt_min (by norm_num) (by linarith)
  have hδ1 : δ ≤ 1/4 := min_le_left _ _
  have hδ2 : δ ≤ (y-x)/4 := min_le_right _ _
  let l := (j:ℝ)+δ
  let r := (j:ℝ)+2*δ
  have hl : (j:ℝ) < l := by dsimp [l]; linarith
  have hlr : l < r := by dsimp [l,r]; linarith
  have hr : r ≤ (j:ℝ)+1 := by dsimp [r]; linarith
  have hsep : r+x < l+y := by dsimp [l,r]; linarith
  have hrx : 0 < r+x := by linarith
  have hly : 0 < l+y := hrx.trans hsep
  let D (M : ℕ) := α*(M:ℝ)^(α-1)
  let L (M : ℕ) := (D M+2)*(r+x)/(α-1)
  let U (M : ℕ) := (D M-2)*(l+y)/(α-1)
  have hD : Tendsto D atTop atTop :=
    ((tendsto_rpow_atTop (sub_pos.mpr hα)).comp tendsto_natCast_atTop_atTop).const_mul_atTop hα0
  have hgap : Tendsto (fun M ↦ U M-L M) atTop atTop := by
    apply tendsto_atTop.2
    intro z
    filter_upwards [hD.eventually (eventually_ge_atTop
      ((z*(α-1)+2*(l+y)+2*(r+x))/(l+y-(r+x))))] with M hM
    have hh := (div_le_iff₀ (sub_pos.mpr hsep)).mp hM
    unfold U L
    rw [← sub_div,le_div_iff₀ (sub_pos.mpr hα)]
    linarith
  obtain ⟨M₀,hM₀⟩ := eventually_atTop.mp ((hgap.eventually (eventually_gt_atTop 1)).and
    (eventually_gt_atTop j))
  let K := max |x| |y|
  have hK : 0 ≤ K := (abs_nonneg x).trans (le_max_left _ _)
  obtain ⟨M,hM,hMK,herr⟩ := poissonScore_uniform_cutoff_on hα2 K hK
    (ε := 1) (η := 1/4) (by norm_num) (by norm_num) M₀
  obtain ⟨hgapM,hjM⟩ := hM₀ M hM
  have hL : 0 ≤ L M := by unfold L D; positivity
  let k : ℕ := ⌊L M⌋₊+1
  have hkL : L M < (k:ℝ) := by
    unfold k
    push_cast
    exact Nat.lt_floor_add_one _
  have hkU : (k:ℝ) < U M := by
    have hh := Nat.floor_le hL
    unfold k
    push_cast
    linarith
  let B := (boxLocation α j) ⁻¹' Ioc l r
  have hB : MeasurableSet B := measurable_boxLocation α j measurableSet_Ioc
  have hBpos : 0 < expMeasure 1 B := mark_interval_positive hα0 j hl hlr hr
  let A (i : ℕ) : Set (ℕ × (ℕ → ℝ)) :=
    if i=j then ({k}:Set ℕ) ×ˢ (Set.pi (Finset.range k : Set ℕ) (fun _ ↦ B))
    else ({0}:Set ℕ) ×ˢ univ
  have hA (i : ℕ) : MeasurableSet (A i) := by
    unfold A
    split
    · exact (measurableSet_singleton _).prod (MeasurableSet.pi ((Finset.finite_toSet _).countable) (fun _ _ ↦ hB))
    · exact (measurableSet_singleton _).prod MeasurableSet.univ
  have hApos (i : ℕ) : 0 < boxLaw α i (A i) := by
    unfold A boxLaw
    split
    · rw [Measure.prod_prod,Measure.infinitePi_pi _ (fun _ _ ↦ hB)]
      exact ENNReal.mul_pos (ENNReal.toReal_pos_iff.mp (poissonMeasure_real_singleton_pos k (boxMass_pos hα0 _))).1.ne'
        (Finset.prod_ne_zero_iff.mpr fun _ _ ↦ hBpos.ne')
    · rw [Measure.prod_prod,measure_univ,mul_one]
      exact (ENNReal.toReal_pos_iff.mp (poissonMeasure_real_singleton_pos 0 (boxMass_pos hα0 _))).1
  let A₀ : Set PoissonSpace := Set.pi (Finset.range M : Set ℕ) A
  have hA₀pos : 0 < μ A₀ := by
    change 0 < Measure.infinitePi (boxLaw α) (Set.pi (Finset.range M : Set ℕ) A)
    rw [Measure.infinitePi_pi _ (fun i _ ↦ hA i)]
    exact bot_lt_iff_ne_bot.mpr (Finset.prod_ne_zero_iff.mpr fun i _ ↦ (hApos i).ne')
  let T : Set ℕ := Ici M
  let S : Set ℕ := Iio M
  let extend (w : T → ℕ × (ℕ → ℝ)) (i : ℕ) : ℕ × (ℕ → ℝ) :=
    if hi : M ≤ i then w ⟨i,hi⟩ else (0,fun _ ↦ 0)
  have hext : Measurable extend := by
    apply measurable_pi_iff.mpr
    intro i
    unfold extend
    split
    · exact measurable_pi_apply _
    · exact measurable_const
  let tail (w : T → ℕ × (ℕ → ℝ)) (v : ℝ) :=
    poissonScoreLimit α (extend w) v + D M
  have htail (v : ℝ) : Measurable (fun w ↦ tail w v) :=
    ((measurable_poissonScoreLimit α v).comp hext).add_const _
  let B₁ : Set (T → ℕ × (ℕ → ℝ)) := {w | |tail w x| < 1 ∧ |tail w y| < 1}
  have hB₁ : MeasurableSet B₁ :=
    (measurableSet_lt (continuous_abs.measurable.comp (htail x)) measurable_const).inter
      (measurableSet_lt (continuous_abs.measurable.comp (htail y)) measurable_const)
  have htailEq : ∀ᵐ ω ∂μ, ∀ v,
      tail (fun i : T ↦ ω i.val) v = poissonScoreLimit α ω v-poissonScore α ω M v := by
    filter_upwards [poisson_path_limit hα hα2] with ω hw
    intro v
    have hs := (hw.2.2.2 v).sub_const (poissonScore α ω M v)
    have ht : Tendsto (fun q : ℕ ↦ poissonScore α (extend (fun i : T ↦ ω i.val)) (2^q) v)
        atTop (𝓝 (poissonScoreLimit α ω v-poissonScore α ω M v-D M)) := by
      refine (hs.sub_const (D M)).congr' ?_
      have hp : Tendsto (fun q : ℕ ↦ (2^q:ℕ)) atTop atTop :=
        tendsto_pow_atTop_atTop_of_one_lt (by norm_num)
      filter_upwards [hp.eventually (eventually_ge_atTop M)] with q hq
      have hsum : (∑ i ∈ Finset.range (2^q), ∑ h ∈ Finset.range
          (extend (fun i : T ↦ ω i.val) i).1,
          (location α (extend (fun i : T ↦ ω i.val)) i h+v)⁻¹) =
          ∑ i ∈ Finset.Ico M (2^q), ∑ h ∈ Finset.range (ω i).1,(location α ω i h+v)⁻¹ := by
        have he : Finset.Ico M (2^q) = (Finset.range (2^q)).filter (fun i ↦ M ≤ i) := by
          ext i; simp [Finset.mem_Ico, and_comm]
        rw [he,Finset.sum_filter]
        apply Finset.sum_congr rfl
        intro i hi
        by_cases hh : M ≤ i
        · simp [extend,location,hh]
        · simp [extend,hh]
      unfold poissonScore D
      rw [hsum,Finset.sum_Ico_eq_sub _ hq]
      ring
    change limsup (fun q : ℕ ↦ poissonScore α (extend (fun i : T ↦ ω i.val)) (2^q) v) atTop + D M = _
    rw [ht.limsup_eq]
    ring
  let B₀ := (fun (ω : PoissonSpace) (i : T) ↦ ω i.val) ⁻¹' B₁
  have hB₀pos : 0 < μ B₀ := by
    let E (v : ℝ) := {ω | 1 ≤ |poissonScoreLimit α ω v-poissonScore α ω M v|}
    have hx := herr hα le_rfl x (le_max_left _ _)
    have hy := herr hα le_rfl y (le_max_right _ _)
    have hsub : B₀ᶜ ≤ᵐ[μ] E x ∪ E y := by
      filter_upwards [htailEq] with ω hw
      simp [B₀,B₁,E,hw,not_lt]
      intro h
      by_cases hx : |poissonScoreLimit α ω x-poissonScore α ω M x| < 1
      · exact Or.inr (h hx)
      · exact Or.inl (le_of_not_gt hx)
    have hlt : μ.real B₀ᶜ < 1 := by
      have he := (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans
        (measureReal_union_le _ _)
      change μ.real B₀ᶜ ≤ μ.real (E x) + μ.real (E y) at he
      change μ.real (E x) < 1/4 at hx
      change μ.real (E y) < 1/4 at hy
      linarith
    have hBm : MeasurableSet B₀ := hB₁.preimage (by fun_prop)
    have hcompl := probReal_compl_eq_one_sub hBm (μ := μ)
    rw [hcompl] at hlt
    exact ENNReal.toReal_pos_iff.mp (by linarith : 0 < μ.real B₀) |>.1
  let A₁ : Set (S → ℕ × (ℕ → ℝ)) := {w | ∀ i : S, w i ∈ A i.val}
  have hA₁ : MeasurableSet A₁ := by
    have he : A₁ = ⋂ i : S, (fun w ↦ w i) ⁻¹' A i.val := by ext; simp [A₁]
    rw [he]
    exact MeasurableSet.iInter fun i ↦ (hA _).preimage (measurable_pi_apply i)
  have hAeq : A₀ = (fun ω (i : S) ↦ ω i.val) ⁻¹' A₁ := by
    ext ω
    simp [A₀,A₁,S,Set.mem_pi]
  have hi := (independent_boxes α).1.indepFun_set S T
    (Set.disjoint_left.mpr fun i hi hj ↦ not_lt_of_ge (show M ≤ i from hj) (show i < M from hi)) (fun i ↦ measurable_pi_apply i)
  have hAB : 0 < μ (A₀∩B₀) := by
    rw [hAeq]
    change 0 < μ ((fun ω (i : S) ↦ ω i.val) ⁻¹' A₁ ∩
      (fun ω (i : T) ↦ ω i.val) ⁻¹' B₁)
    rw [hi.measure_inter_preimage_eq_mul _ _ hA₁ hB₁,← hAeq]
    exact ENNReal.mul_pos hA₀pos.ne' hB₀pos.ne'
  change 0 < μ.map (poissonRoot α) (Ioo x y)
  rw [Measure.map_apply (measurable_poissonRoot α) measurableSet_Ioo]
  apply hAB.trans_le
  apply measure_mono_ae
  filter_upwards [poisson_path_limit hα hα2,poisson_location_support hα0,htailEq] with ω hw hloc he
  rintro ⟨ha,hb⟩
  have ha' (i : ℕ) (hi : i<M) : ω i ∈ A i := ha i (Finset.mem_range.mpr hi)
  have hjA : ω j ∈ ({k}:Set ℕ) ×ˢ (Set.pi (Finset.range k : Set ℕ) (fun _ ↦ B)) := by
    simpa [A] using ha' j hjM
  have hjk : (ω j).1 = k := by simpa [A] using hjA.1
  have hjloc (i : ℕ) (hi : i < (ω j).1) : location α ω j i ∈ Ioc l r := by
    have hh : (ω j).2 i ∈ B := hjA.2 i (Finset.mem_range.mpr (hjk ▸ hi))
    exact hh
  have hzero (i : ℕ) (hi : i<M) (hij : i≠j) : (ω i).1=0 := by
    have hh := ha' i hi
    simpa [A,hij] using hh
  have hfeas : poissonFeasible α ω x := by
    intro i h hh
    by_cases hi : i<M
    · by_cases hij : i=j
      · subst i
        linarith [(hjloc h hh).1]
      · rw [hzero i hi hij] at hh
        omega
    · have hi' : (M:ℝ) ≤ i := Nat.cast_le.mpr (le_of_not_gt hi)
      linarith [(hloc i h).1,neg_abs_le x,le_max_left |x| |y|]
  have hsum (v : ℝ) : poissonScore α ω M v =
      (α-1)*(∑ i ∈ Finset.range k,(location α ω j i+v)⁻¹)-D M := by
    unfold poissonScore D
    rw [Finset.sum_eq_single_of_mem j (Finset.mem_range.mpr hjM)]
    · rw [hjk]
    · intro i hi hij
      rw [hzero i (Finset.mem_range.mp hi) hij]
      simp
  have hxsum : (k:ℝ)/(r+x) ≤ ∑ i ∈ Finset.range k,(location α ω j i+x)⁻¹ := by
    rw [show (k:ℝ)/(r+x) = ∑ _i ∈ Finset.range k,(r+x)⁻¹ by simp [div_eq_mul_inv,nsmul_eq_mul]]
    apply Finset.sum_le_sum
    intro i hi
    have hh := hjloc i (by rw [hjk]; exact Finset.mem_range.mp hi)
    exact (inv_le_inv₀ hrx (hfeas j i (by rw [hjk]; exact Finset.mem_range.mp hi))).mpr (by linarith [hh.2])
  have hysum : (∑ i ∈ Finset.range k,(location α ω j i+y)⁻¹) ≤ (k:ℝ)/(l+y) := by
    rw [show (k:ℝ)/(l+y) = ∑ _i ∈ Finset.range k,(l+y)⁻¹ by simp [div_eq_mul_inv,nsmul_eq_mul]]
    apply Finset.sum_le_sum
    intro i hi
    have hh := hjloc i (by rw [hjk]; exact Finset.mem_range.mp hi)
    exact (inv_le_inv₀ (by linarith [hh.1] : 0 < location α ω j i+y) hly).mpr (by linarith [hh.1])
  have hxscore : 2 < poissonScore α ω M x := by
    have hk := (div_lt_iff₀ (sub_pos.mpr hα)).mp hkL
    have hh := (lt_div_iff₀ hrx).mpr (show (D M+2)*(r+x) < (α-1)*k by linarith)
    rw [hsum]
    have hb := mul_le_mul_of_nonneg_left hxsum (sub_pos.mpr hα).le
    rw [← mul_div_assoc] at hb
    linarith
  have hyscore : poissonScore α ω M y < -2 := by
    have hk := (lt_div_iff₀ (sub_pos.mpr hα)).mp hkU
    have hh := (div_lt_iff₀ hly).mpr (show (α-1)*k < (D M-2)*(l+y) by linarith)
    rw [hsum]
    have hb := mul_le_mul_of_nonneg_left hysum (sub_pos.mpr hα).le
    rw [← mul_div_assoc] at hb
    linarith
  change |tail (fun i : T ↦ ω i.val) x| < 1 ∧ |tail (fun i : T ↦ ω i.val) y| < 1 at hb
  rw [he,he] at hb
  have hbx : |poissonScoreLimit α ω x-poissonScore α ω M x| < 1 := by
    exact hb.1
  have hby : |poissonScoreLimit α ω y-poissonScore α ω M y| < 1 := by
    exact hb.2
  refine ⟨(poisson_root_tail hw.2.2.1 hw.1 hw.2.1).mpr (Or.inr (by linarith [(abs_lt.mp hbx).1])),?_⟩
  have hyfeas : poissonFeasible α ω y := fun i h hh ↦ by linarith [hfeas i h hh]
  by_contra! hn
  have hneg : poissonScoreLimit α ω y < 0 := by linarith [(abs_lt.mp hby).2]
  have hh := hw.2.2.1.antitoneOn hyfeas hw.1 hn
  rw [hw.2.1] at hh
  linarith

end Asymptotics.Endpoint
end
