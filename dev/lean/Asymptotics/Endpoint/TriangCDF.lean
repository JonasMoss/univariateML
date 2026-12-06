module

public import Asymptotics.Basic.Limit
import Mathlib.Probability.Moments.Variance
import Mathlib.Analysis.PSeries

set_option linter.style.header false

public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal BigOperators

namespace Asymptotics.Endpoint.Triang

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

@[expose] noncomputable def countSet (s : IIDSample P ν) (A : Set ℝ) (n : ℕ) (ω : Ω) :=
  ∑ i ∈ Finset.range n, A.indicator (fun _ ↦ (1:ℝ)) (s.obs i ω)

theorem countSet_moments (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A) (n : ℕ) :
    MemLp (countSet s A n) 2 P ∧
    (∫ ω,countSet s A n ω ∂P) = (n:ℝ)*ν.real A ∧
    Var[countSet s A n;P] ≤ (n:ℝ)*ν.real A := by
  let f := A.indicator (fun _ : ℝ ↦ (1:ℝ))
  let X i := f ∘ s.obs i
  have hf : Measurable f := measurable_const.indicator hA
  have hF : MemLp f 2 ν := (memLp_const _).indicator hA.nullMeasurableSet
  have hX i : MemLp (X i) 2 P := (s.law i).memLp_comp hF
  have hm : (∫ x,f x ∂ν)=ν.real A := by
    unfold f
    rw [integral_indicator hA,integral_const]
    simp [measureReal_def]
  have hsq : (fun x ↦ f x^2)=f := by
    funext x; by_cases hx : x∈A <;> simp [f,hx]
  have hmX i : (∫ ω,X i ω ∂P)=ν.real A :=
    ((s.law i).integral_comp hf.aestronglyMeasurable).trans hm
  have hvX i : Var[X i;P] ≤ ν.real A := by
    rw [variance_eq_sub (hX i)]
    have he : (∫ ω,(X i ω)^2 ∂P)=ν.real A := by
      calc
        _ = (∫ x,f x^2 ∂ν) := (s.law i).integral_comp (hf.pow_const 2).aestronglyMeasurable
        _ = _ := by rw [hsq,hm]
    change (∫ ω, (X i ω)^2 ∂P) - (∫ ω, X i ω ∂P)^2 ≤ ν.real A
    rw [he]
    exact sub_le_self _ (sq_nonneg _)
  have hInd := s.independent.comp (fun _ ↦ f) (fun _ ↦ hf)
  have he : countSet s A n = ∑ i ∈ Finset.range n,X i := by
    funext ω; simp [countSet,X,f,Finset.sum_apply]
  rw [he]
  refine ⟨memLp_finsetSum' _ (fun i _ ↦ hX i), ?_, ?_⟩
  · simp only [Finset.sum_apply]
    rw [integral_finsetSum _ (fun i _ ↦ (hX i).integrable one_le_two)]
    simp_rw [hmX,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  · rw [IndepFun.variance_sum (fun i _ ↦ hX i) (fun i _ j _ hij ↦ hInd.indepFun hij)]
    calc
      _ ≤ ∑ i ∈ Finset.range n,ν.real A := Finset.sum_le_sum fun i _ ↦ hvX i
      _ = _ := by simp

theorem countSet_tail (s : IIDSample P ν) {A : Set ℝ} (hA : MeasurableSet A)
    (n : ℕ) {t : ℝ} (ht : 0 < t) :
    P {ω | t ≤ |countSet s A n ω-(n:ℝ)*ν.real A|} ≤
      ENNReal.ofReal ((n:ℝ)*ν.real A/t^2) := by
  obtain ⟨hLp,hm,hv⟩ := countSet_moments s hA n
  have h := meas_ge_le_variance_div_sq hLp ht
  rw [hm] at h
  exact h.trans (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right hv (sq_nonneg _)))

@[expose] noncomputable def ecdf (s : IIDSample P ν) (n : ℕ) (ω : Ω) (x : ℝ) :=
  (n:ℝ)⁻¹ * countSet s (Iic x) n ω

theorem ecdf_mono (s : IIDSample P ν) (n : ℕ) (ω : Ω) : Monotone (ecdf s n ω) := by
  intro x y hxy
  unfold ecdf countSet
  apply mul_le_mul_of_nonneg_left _ (inv_nonneg.mpr (Nat.cast_nonneg _))
  apply Finset.sum_le_sum
  intro i _
  by_cases hx : s.obs i ω ≤ x
  · have hy := hx.trans hxy
    simp [hx,hy]
  · by_cases hy : s.obs i ω ≤ y <;> simp [hx,hy]

theorem ecdf_tail (s : IIDSample P ν) {n : ℕ} (hn : 0 < n) (x : ℝ) {t : ℝ}
    (ht : 0 < t) :
    P {ω | t ≤ (Real.sqrt (n:ℝ))*|ecdf s n ω x-ν.real (Iic x)|} ≤
      ENNReal.ofReal (1/t^2) := by
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hs := Real.sqrt_pos.mpr hn'
  have h := countSet_tail s (measurableSet_Iic (a := x)) n (mul_pos ht hs)
  have hsub : {ω | t ≤ (Real.sqrt (n:ℝ))*|ecdf s n ω x-ν.real (Iic x)|} ⊆
      {ω | t*Real.sqrt (n:ℝ) ≤ |countSet s (Iic x) n ω-(n:ℝ)*ν.real (Iic x)|} := by
    intro ω hw
    change t ≤ Real.sqrt (n:ℝ)*|ecdf s n ω x-ν.real (Iic x)| at hw
    unfold ecdf at hw
    have he : (n:ℝ)⁻¹*countSet s (Iic x) n ω-ν.real (Iic x) =
        (countSet s (Iic x) n ω-(n:ℝ)*ν.real (Iic x))/(n:ℝ) := by field_simp
    rw [he,abs_div,abs_of_pos hn'] at hw
    have hmul := mul_le_mul_of_nonneg_right hw hs.le
    rwa [mul_comm (Real.sqrt (n:ℝ)) _,mul_assoc,← pow_two,
      Real.sq_sqrt hn'.le,div_mul_cancel₀ _ hn'.ne'] at hmul
  refine (measure_mono hsub).trans (h.trans (ENNReal.ofReal_le_ofReal ?_))
  rw [mul_pow,Real.sq_sqrt hn'.le]
  have hmass : ν.real (Iic x) ≤ 1 := by
    rw [← probReal_univ (μ := ν)]
    exact measureReal_mono (subset_univ _)
  rw [show (n:ℝ)*ν.real (Iic x)/(t^2*(n:ℝ))=ν.real (Iic x)/t^2 by field_simp]
  exact div_le_div_of_nonneg_right hmass (sq_nonneg _)

/-- A relative uniform empirical-CDF bound. Unlike a DKW bound
it allows a small linear error away from the fixed center. This is
sufficient to absorb the mode error in a mixed-rate localization. -/
theorem relative_ecdf (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    (c L ε D : ℝ) (hL : 0 ≤ L) (hε : 0<ε) (hD : 0<D)
    (hF : ∀ x y : ℝ, x ≤ y → ν.real (Iic y)-ν.real (Iic x) ≤ L*(y-x)) :
    P {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)| ≤
      (2*ε+L)*D/Real.sqrt (n:ℝ)+ε*|x-c|} ≤
      2 * ENNReal.ofReal ((∑' j : ℕ, 1/((j:ℝ)+1)^2)/(ε*D)^2) := by
  let N := Real.sqrt (n:ℝ)
  have hN : 0 < N := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  let d := D/N
  have hd : 0 < d := div_pos hD hN
  let xplus (j : ℕ) := c+(j:ℝ)*d
  let xminus (j : ℕ) := c-(j:ℝ)*d
  let A (j : ℕ) := {ω | ε*D*((j:ℝ)+1) ≤ N*|ecdf s n ω (xplus j)-ν.real (Iic (xplus j))|}
  let B (j : ℕ) := {ω | ε*D*((j:ℝ)+1) ≤ N*|ecdf s n ω (xminus j)-ν.real (Iic (xminus j))|}
  let Z := fun j : ℕ ↦ 1/((j:ℝ)+1)^2
  have hZ : Summable Z := by
    simpa [Z,Real.rpow_two] using (Real.summable_one_div_nat_add_rpow 1 2).mpr (by norm_num)
  have hK : Summable (fun j : ℕ ↦ Z j/(ε*D)^2) := hZ.div_const _
  have hA j : P (A j) ≤ ENNReal.ofReal (Z j/(ε*D)^2) := by
    apply (ecdf_tail s hn (xplus j) (show 0 < ε*D*((j:ℝ)+1) by positivity)).trans
    apply le_of_eq
    congr 1
    unfold Z
    field_simp [hε.ne',hD.ne',show (j:ℝ)+1 ≠ 0 by positivity]
    <;> ring
  have hB j : P (B j) ≤ ENNReal.ofReal (Z j/(ε*D)^2) := by
    apply (ecdf_tail s hn (xminus j) (show 0 < ε*D*((j:ℝ)+1) by positivity)).trans
    apply le_of_eq
    congr 1
    unfold Z
    field_simp [hε.ne',hD.ne',show (j:ℝ)+1 ≠ 0 by positivity]
    <;> ring
  have hsum : (∑' j : ℕ, ENNReal.ofReal (Z j/(ε*D)^2)) =
      ENNReal.ofReal ((∑' j : ℕ,Z j)/(ε*D)^2) := by
    rw [← ENNReal.ofReal_tsum_of_nonneg (fun j ↦ by dsimp [Z]; positivity) hK,
      tsum_div_const]
  have hsub : {ω | ¬ ∀ x : ℝ, |ecdf s n ω x-ν.real (Iic x)| ≤
      (2*ε+L)*D/N+ε*|x-c|} ⊆ (⋃ j, A j) ∪ (⋃ j, B j) := by
    intro ω hw
    by_contra! hbad
    apply hw
    have hp (j : ℕ) : |ecdf s n ω (xplus j)-ν.real (Iic (xplus j))| ≤ ε*d*((j:ℝ)+1) := by
      have hh : ω ∉ A j := fun hj ↦ hbad (Or.inl (mem_iUnion.mpr ⟨j,hj⟩))
      have hh' : N*|ecdf s n ω (xplus j)-ν.real (Iic (xplus j))| < ε*D*((j:ℝ)+1) :=
        lt_of_not_ge hh
      rw [show ε*d*((j:ℝ)+1)=ε*D*((j:ℝ)+1)/N by dsimp [d]; ring]
      exact (le_div_iff₀ hN).mpr (by linarith [hh'])
    have hm (j : ℕ) : |ecdf s n ω (xminus j)-ν.real (Iic (xminus j))| ≤ ε*d*((j:ℝ)+1) := by
      have hh : ω ∉ B j := fun hj ↦ hbad (Or.inr (mem_iUnion.mpr ⟨j,hj⟩))
      have hh' : N*|ecdf s n ω (xminus j)-ν.real (Iic (xminus j))| < ε*D*((j:ℝ)+1) :=
        lt_of_not_ge hh
      rw [show ε*d*((j:ℝ)+1)=ε*D*((j:ℝ)+1)/N by dsimp [d]; ring]
      exact (le_div_iff₀ hN).mpr (by linarith [hh'])
    intro x
    have he : (2*ε+L)*D/N=(2*ε+L)*d := by dsimp [d]; ring
    rw [he]
    by_cases hx : c ≤ x
    · let j := ⌊(x-c)/d⌋₊
      have hj : (j:ℝ) ≤ (x-c)/d := Nat.floor_le (div_nonneg (sub_nonneg.mpr hx) hd.le)
      have hj' : (x-c)/d < (j:ℝ)+1 := Nat.lt_floor_add_one _
      have hLx : xplus j ≤ x := by
        unfold xplus
        linarith [(le_div_iff₀ hd).mp hj]
      have hRx : x ≤ xplus (j+1) := by
        unfold xplus
        push_cast
        linarith [(div_lt_iff₀ hd).mp hj']
      have h1 := (abs_le.mp (hp j)).1
      have h2 := (abs_le.mp (hp (j+1))).2
      have h3 := ecdf_mono s n ω hLx
      have h4 := ecdf_mono s n ω hRx
      have h5 := hF (xplus j) x hLx
      have h6 := hF x (xplus (j+1)) hRx
      have h7 : (j:ℝ)*d ≤ x-c := (le_div_iff₀ hd).mp hj
      have h8 : xplus (j+1)-xplus j=d := by unfold xplus; push_cast; ring
      rw [abs_of_nonneg (sub_nonneg.mpr hx)]
      apply abs_le.mpr
      constructor <;> push_cast at h2 <;>
        nlinarith [mul_le_mul_of_nonneg_left h7 hε.le,
          mul_le_mul_of_nonneg_left hLx hL,mul_le_mul_of_nonneg_left hRx hL,
          congrArg (fun z : ℝ ↦ L*z) h8]
    · have hx' : x ≤ c := (lt_of_not_ge hx).le
      let j := ⌊(c-x)/d⌋₊
      have hj : (j:ℝ) ≤ (c-x)/d := Nat.floor_le (div_nonneg (sub_nonneg.mpr hx') hd.le)
      have hj' : (c-x)/d < (j:ℝ)+1 := Nat.lt_floor_add_one _
      have hLx : xminus (j+1) ≤ x := by
        unfold xminus
        push_cast
        linarith [(div_lt_iff₀ hd).mp hj']
      have hRx : x ≤ xminus j := by
        unfold xminus
        linarith [(le_div_iff₀ hd).mp hj]
      have h1 := (abs_le.mp (hm (j+1))).1
      have h2 := (abs_le.mp (hm j)).2
      have h3 := ecdf_mono s n ω hLx
      have h4 := ecdf_mono s n ω hRx
      have h5 := hF (xminus (j+1)) x hLx
      have h6 := hF x (xminus j) hRx
      have h7 : (j:ℝ)*d ≤ c-x := (le_div_iff₀ hd).mp hj
      have h8 : xminus j-xminus (j+1)=d := by unfold xminus; push_cast; ring
      rw [abs_of_nonpos (sub_nonpos.mpr hx')]
      apply abs_le.mpr
      constructor <;> push_cast at h1 <;>
        nlinarith [mul_le_mul_of_nonneg_left h7 hε.le,
          mul_le_mul_of_nonneg_left hLx hL,mul_le_mul_of_nonneg_left hRx hL,
          congrArg (fun z : ℝ ↦ L*z) h8]
  apply (measure_mono hsub).trans
  calc
    _ ≤ P (⋃ j,A j)+P (⋃ j,B j) := measure_union_le _ _
    _ ≤ (∑' j,P (A j))+(∑' j,P (B j)) :=
      add_le_add (measure_iUnion_le _) (measure_iUnion_le _)
    _ ≤ (∑' j, ENNReal.ofReal (Z j/(ε*D)^2))+
        (∑' j, ENNReal.ofReal (Z j/(ε*D)^2)) :=
      add_le_add (tsum_le_tsum hA) (tsum_le_tsum hB)
    _ = _ := by rw [hsum,two_mul]

theorem ecdf_diff_interval (s : IIDSample P ν) (n : ℕ) (ω : Ω)
    {x y : ℝ} (hxy : x ≤ y) :
    ecdf s n ω y-ecdf s n ω x = (n:ℝ)⁻¹*countSet s (Ioc x y) n ω := by
  unfold ecdf countSet
  rw [← mul_sub,← Finset.sum_sub_distrib]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  by_cases hx : s.obs i ω ≤ x
  · have hy := hx.trans hxy
    simp [hx,hy,not_lt.mpr hx]
  · by_cases hy : s.obs i ω ≤ y
    · simp [hx,hy,lt_of_not_ge hx]
    · simp [hx,hy]

theorem cdf_diff_interval {x y : ℝ} (hxy : x ≤ y) :
    ν.real (Iic y)-ν.real (Iic x)=ν.real (Ioc x y) := by
  have hU : Iic x ∪ Ioc x y=Iic y := by
    ext z
    simp only [mem_union,mem_Iic,mem_Ioc]
    constructor
    · rintro (h|h)
      · exact h.trans hxy
      · exact h.2
    · intro h
      by_cases hz : z≤x
      · exact Or.inl hz
      · exact Or.inr ⟨lt_of_not_ge hz,h⟩
  rw [← hU,measureReal_union (by exact disjoint_left.mpr (fun _ hx hy ↦ not_lt_of_ge hx hy.1)) measurableSet_Ioc]
  ring

@[expose] noncomputable def ecdfIncrement (s : IIDSample P ν) (n : ℕ) (ω : Ω) (c x : ℝ) :=
  ecdf s n ω x-ν.real (Iic x)-(ecdf s n ω c-ν.real (Iic c))

theorem ecdf_increment_tail (s : IIDSample P ν) {n : ℕ} (hn : 0<n)
    (c x : ℝ) {t : ℝ} (ht : 0<t) :
    P {ω | t ≤ Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x|} ≤
      ENNReal.ofReal (ν.real (Ioc (min c x) (max c x))/t^2) := by
  let A := Ioc (min c x) (max c x)
  have he (ω : Ω) : |ecdfIncrement s n ω c x| =
      |(n:ℝ)⁻¹*countSet s A n ω-ν.real A| := by
    unfold ecdfIncrement A
    by_cases hx : c ≤ x
    · rw [min_eq_left hx,max_eq_right hx]
      rw [show ecdf s n ω x-ν.real (Iic x)-(ecdf s n ω c-ν.real (Iic c))=
        ecdf s n ω x-ecdf s n ω c-(ν.real (Iic x)-ν.real (Iic c)) by ring,
        ecdf_diff_interval s n ω hx,cdf_diff_interval hx]
    · have hx' := (lt_of_not_ge hx).le
      rw [min_eq_right hx',max_eq_left hx']
      rw [show ecdf s n ω x-ν.real (Iic x)-(ecdf s n ω c-ν.real (Iic c))=
        -(ecdf s n ω c-ecdf s n ω x-(ν.real (Iic c)-ν.real (Iic x))) by ring,
        abs_neg,ecdf_diff_interval s n ω hx',cdf_diff_interval hx']
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hs := Real.sqrt_pos.mpr hn'
  have h := countSet_tail s (A:=A) measurableSet_Ioc n (mul_pos ht hs)
  have hsub : {ω | t ≤ Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x|} ⊆
      {ω | t*Real.sqrt (n:ℝ) ≤ |countSet s A n ω-(n:ℝ)*ν.real A|} := by
    intro ω hw
    change t ≤ Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x| at hw
    rw [he,
      show (n:ℝ)⁻¹*countSet s A n ω-ν.real A =
        (countSet s A n ω-(n:ℝ)*ν.real A)/(n:ℝ) by field_simp,
      abs_div,abs_of_pos hn'] at hw
    have hh := mul_le_mul_of_nonneg_right hw hs.le
    rwa [mul_comm (Real.sqrt (n:ℝ)) _,mul_assoc,← pow_two,
      Real.sq_sqrt hn'.le,div_mul_cancel₀ _ hn'.ne'] at hh
  refine (measure_mono hsub).trans (h.trans_eq ?_)
  congr 1
  rw [mul_pow,Real.sq_sqrt hn'.le]
  field_simp
  rfl

/-- Local empirical-process increment at arbitrary (not necessarily
measurable) evaluation points inside any fixed root-n window.
A finite grid suffices since each increment has vanishing variance. -/
theorem local_ecdf_increment (s : IIDSample P ν) (c L K : ℝ) (hL : 0 ≤ L) (hK : 0<K)
    (hF : ∀ x y : ℝ, x ≤ y → ν.real (Iic y)-ν.real (Iic x) ≤ L*(y-x))
    {ε : ℝ} (hε : 0<ε) :
    Tendsto (fun (n : ℕ) ↦ P {ω | ¬ ∀ x : ℝ, |x-c| ≤ K/Real.sqrt (n:ℝ) →
      Real.sqrt (n:ℝ)*|ecdfIncrement s n ω c x| ≤ ε}) atTop (𝓝 0) := by
  obtain ⟨m,hm⟩ := exists_nat_gt (2*L*K/ε+1)
  have hm0 : 0 < (m:ℝ) := by nlinarith [div_nonneg (mul_nonneg (mul_nonneg (by norm_num : 0≤(2:ℝ)) hL) hK.le) hε.le]
  have hm' : L*K/(m:ℝ) < ε/2 := by
    rw [div_lt_iff₀ hm0]
    have hh := (div_lt_iff₀ hε).mp (show 2*L*K/ε < (m:ℝ) by linarith)
    nlinarith
  let N (n : ℕ) := Real.sqrt (n:ℝ)
  let d n := K/(N n*(m:ℝ))
  let xp (n j : ℕ) := c+(j:ℝ)*d n
  let xm (n j : ℕ) := c-(j:ℝ)*d n
  let A (n : ℕ) (j : Fin (m+2)) :=
    {ω | ε/2 ≤ N n*|ecdfIncrement s n ω c (xp n j)|}
  let B (n : ℕ) (j : Fin (m+2)) :=
    {ω | ε/2 ≤ N n*|ecdfIncrement s n ω c (xm n j)|}
  have hlim : Tendsto (fun n ↦ ENNReal.ofReal ((m:ℝ)+2) *
      ENNReal.ofReal (L*((m:ℝ)+1)*d n/(ε/2)^2)*2) atTop (𝓝 0) := by
    have hN : Tendsto N atTop atTop := Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
    have hd := ((hN.atTop_mul_const hm0).inv_tendsto_atTop.const_mul K)
    have hd' : Tendsto d atTop (𝓝 0) := by simpa [d,div_eq_mul_inv] using hd
    have h := (((hd'.const_mul (L*((m:ℝ)+1))).div_const ((ε/2)^2)).const_mul ((m:ℝ)+2)).mul_const 2
    simp only [mul_zero,zero_div,zero_mul] at h
    have h' := ENNReal.tendsto_ofReal h
    rw [ENNReal.ofReal_zero] at h'
    refine h'.congr fun n ↦ ?_
    rw [ENNReal.ofReal_mul (mul_nonneg (by positivity) (div_nonneg (mul_nonneg (mul_nonneg hL (by positivity)) (by unfold d; positivity)) (sq_nonneg _))),
      ENNReal.ofReal_mul (by positivity)]
    norm_num
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hN : 0 < N n := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hd : 0 < d n := div_pos hK (mul_pos hN hm0)
  have hND : N n*d n=K/(m:ℝ) := by unfold d; field_simp
  have hmass (j : Fin (m+2)) :
      ν.real (Ioc (min c (xp n j)) (max c (xp n j))) ≤ L*((m:ℝ)+1)*d n := by
    have hcx : c ≤ xp n j := by unfold xp; exact le_add_of_nonneg_right (mul_nonneg (Nat.cast_nonneg _) hd.le)
    rw [min_eq_left hcx,max_eq_right hcx,← cdf_diff_interval hcx]
    have h := hF c (xp n j) hcx
    unfold xp at h
    have hj : (j:ℝ) ≤ (m:ℝ)+1 := by exact_mod_cast (show (j:ℕ) ≤ m+1 by omega)
    nlinarith [mul_le_mul_of_nonneg_right hj (mul_nonneg hL hd.le)]
  have hmass' (j : Fin (m+2)) :
      ν.real (Ioc (min c (xm n j)) (max c (xm n j))) ≤ L*((m:ℝ)+1)*d n := by
    have hcx : xm n j ≤ c := by unfold xm; exact sub_le_self _ (mul_nonneg (Nat.cast_nonneg _) hd.le)
    rw [min_eq_right hcx,max_eq_left hcx,← cdf_diff_interval hcx]
    have h := hF (xm n j) c hcx
    unfold xm at h
    have hj : (j:ℝ) ≤ (m:ℝ)+1 := by exact_mod_cast (show (j:ℕ) ≤ m+1 by omega)
    nlinarith [mul_le_mul_of_nonneg_right hj (mul_nonneg hL hd.le)]
  have ha j : P (A n j) ≤ ENNReal.ofReal (L*((m:ℝ)+1)*d n/(ε/2)^2) :=
    (ecdf_increment_tail s hn c (xp n j) (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (hmass j) (sq_nonneg _)))
  have hb j : P (B n j) ≤ ENNReal.ofReal (L*((m:ℝ)+1)*d n/(ε/2)^2) :=
    (ecdf_increment_tail s hn c (xm n j) (by linarith)).trans
      (ENNReal.ofReal_le_ofReal (div_le_div_of_nonneg_right (hmass' j) (sq_nonneg _)))
  have hsub : {ω | ¬ ∀ x : ℝ, |x-c| ≤ K/N n →
      N n*|ecdfIncrement s n ω c x| ≤ ε} ⊆ (⋃ j,A n j) ∪ (⋃ j,B n j) := by
    intro ω hw
    by_contra hbad
    apply hw
    have hp (j : Fin (m+2)) : N n*|ecdfIncrement s n ω c (xp n j)| ≤ ε/2 := by
      have ht : ω ∉ A n j := fun hj ↦ hbad (Or.inl (mem_iUnion.mpr ⟨j,hj⟩))
      exact (lt_of_not_ge ht).le
    have hq (j : Fin (m+2)) : N n*|ecdfIncrement s n ω c (xm n j)| ≤ ε/2 := by
      have ht : ω ∉ B n j := fun hj ↦ hbad (Or.inr (mem_iUnion.mpr ⟨j,hj⟩))
      exact (lt_of_not_ge ht).le
    have bracket {l x y : ℝ} (hl : l≤x) (hy : x≤y) (hdy : y-l=d n)
        (hll : N n*|ecdfIncrement s n ω c l|≤ε/2)
        (hyy : N n*|ecdfIncrement s n ω c y|≤ε/2) :
        N n*|ecdfIncrement s n ω c x|≤ε := by
      rw [← abs_of_pos hN,← abs_mul] at hll hyy ⊢
      have h1 := (abs_le.mp hll).1
      have h2 := (abs_le.mp hyy).2
      have h3 := ecdf_mono s n ω hl
      have h4 := ecdf_mono s n ω hy
      have h5 := hF l x hl
      have h6 := hF x y hy
      have h7 : N n*L*d n < ε/2 := by
        rw [show N n*L*d n=L*(N n*d n) by ring,hND]
        convert hm' using 1 <;> ring
      apply abs_le.mpr
      constructor
      · unfold ecdfIncrement at h1 ⊢
        nlinarith [mul_le_mul_of_nonneg_left h3 hN.le,
          mul_le_mul_of_nonneg_left h5 hN.le,
          mul_le_mul_of_nonneg_left (show L*(x-l)≤L*d n by nlinarith [mul_le_mul_of_nonneg_left hy hL]) hN.le]
      · unfold ecdfIncrement at h2 ⊢
        nlinarith [mul_le_mul_of_nonneg_left h4 hN.le,
          mul_le_mul_of_nonneg_left h6 hN.le,
          mul_le_mul_of_nonneg_left (show L*(y-x)≤L*d n by nlinarith [mul_le_mul_of_nonneg_left hl hL]) hN.le]
    intro x hx
    by_cases hcx : c≤x
    · rw [abs_of_nonneg (sub_nonneg.mpr hcx)] at hx
      let j := ⌊(x-c)/d n⌋₊
      have hJ : (x-c)/d n ≤ m := by
        rw [div_le_iff₀ hd]
        have he : (m:ℝ)*d n=K/N n := by unfold d; field_simp
        rwa [he]
      have hj : (j:ℝ) ≤ (x-c)/d n := Nat.floor_le (div_nonneg (sub_nonneg.mpr hcx) hd.le)
      have hj' : (x-c)/d n < (j:ℝ)+1 := Nat.lt_floor_add_one _
      have hjm : j≤m := by exact_mod_cast hj.trans hJ
      let j0 : Fin (m+2) := ⟨j,by omega⟩
      let j1 : Fin (m+2) := ⟨j+1,by omega⟩
      apply bracket (l:=xp n j0) (y:=xp n j1)
      · unfold xp j0; linarith [(le_div_iff₀ hd).mp hj]
      · unfold xp j1; push_cast; linarith [(div_lt_iff₀ hd).mp hj']
      · unfold xp j0 j1; push_cast; ring
      · exact hp j0
      · exact hp j1
    · have hcx' := (lt_of_not_ge hcx).le
      rw [abs_of_nonpos (sub_nonpos.mpr hcx')] at hx
      let j := ⌊(c-x)/d n⌋₊
      have hJ : (c-x)/d n ≤ m := by
        rw [div_le_iff₀ hd]
        have he : (m:ℝ)*d n=K/N n := by unfold d; field_simp
        rw [he]; linarith
      have hj : (j:ℝ) ≤ (c-x)/d n := Nat.floor_le (div_nonneg (sub_nonneg.mpr hcx') hd.le)
      have hj' : (c-x)/d n < (j:ℝ)+1 := Nat.lt_floor_add_one _
      have hjm : j≤m := by exact_mod_cast hj.trans hJ
      let j0 : Fin (m+2) := ⟨j,by omega⟩
      let j1 : Fin (m+2) := ⟨j+1,by omega⟩
      apply bracket (l:=xm n j1) (y:=xm n j0)
      · unfold xm j1; push_cast; linarith [(div_lt_iff₀ hd).mp hj']
      · unfold xm j0; linarith [(le_div_iff₀ hd).mp hj]
      · unfold xm j0 j1; push_cast; ring
      · exact hq j1
      · exact hq j0
  apply (measure_mono hsub).trans
  have ha' : P (⋃ j,A n j) ≤ ENNReal.ofReal ((m:ℝ)+2)*
      ENNReal.ofReal (L*((m:ℝ)+1)*d n/(ε/2)^2) := by
    refine (measure_iUnion_le _).trans ?_
    refine (tsum_le_tsum ha).trans_eq ?_
    simp [ENNReal.ofReal_natCast,tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
      ENNReal.ofReal_add (Nat.cast_nonneg _) (by norm_num : 0 ≤ (2:ℝ))]
  have hb' : P (⋃ j,B n j) ≤ ENNReal.ofReal ((m:ℝ)+2)*
      ENNReal.ofReal (L*((m:ℝ)+1)*d n/(ε/2)^2) := by
    refine (measure_iUnion_le _).trans ?_
    refine (tsum_le_tsum hb).trans_eq ?_
    simp [ENNReal.ofReal_natCast,tsum_fintype,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
      ENNReal.ofReal_add (Nat.cast_nonneg _) (by norm_num : 0 ≤ (2:ℝ))]
  exact (measure_union_le _ _).trans ((add_le_add ha' hb').trans_eq (by rw [mul_two]))

end Asymptotics.Endpoint.Triang
end
