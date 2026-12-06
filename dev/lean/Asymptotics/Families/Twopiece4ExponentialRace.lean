module
public import TauCeti.Probability.Distributions.Exponential.Basic
import TauCeti.MeasureTheory.Constructions.Pi
import TauCeti.MeasureTheory.Integral.Pi
import Mathlib.MeasureTheory.Measure.Prod
import Mathlib.Probability.Independence.InfinitePi
import Mathlib.GroupTheory.Perm.Fin

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory TauCeti.Probability
open scoped ENNReal
namespace Asymptotics.Twopiece4ExponentialRace

noncomputable def product (n : ℕ) (r : ℝ) : Measure (Fin n→ℝ) :=
  Measure.pi fun _ ↦ expMeasure r

theorem shifted_restrict {r t : ℝ} (hr : 0<r) (ht : 0≤t) :
    ((expMeasure r).restrict (Ioi t)).map (fun x ↦ x-t) =
      ENNReal.ofReal (exp (-(r*t))) • expMeasure r := by
  have h := map_sub_cond_expMeasure hr ht
  rw [ProbabilityTheory.cond,Measure.map_smul _ (show AEMeasurable (fun x : ℝ ↦ x-t) _ from (measurable_id.sub_const t).aemeasurable),measure_Ioi_expMeasure hr,ite_eq_left ht] at h
  have he := congrArg (fun m : Measure ℝ ↦ ENNReal.ofReal (exp (-(r*t))) • m) h
  rw [smul_smul,ENNReal.mul_inv_cancel (by positivity) ENNReal.ofReal_ne_top,one_smul] at he
  exact he

theorem pi_smul_const {n : ℕ} (μ : Measure ℝ) [IsFiniteMeasure μ]
    {a : ℝ≥0∞} (ha : a≠∞) :
    Measure.pi (fun _ : Fin n ↦ a • μ) = a^n • Measure.pi (fun _ : Fin n ↦ μ) := by
  have : IsFiniteMeasure (a • μ) := ⟨by rw [smul_apply,smul_eq_mul]; exact ENNReal.mul_lt_top ha.lt_top (measure_lt_top _ _)⟩
  apply Measure.pi_eq
  intro s hs
  rw [smul_apply,smul_eq_mul,Measure.pi_pi]
  simp only [smul_apply,smul_eq_mul,Finset.prod_mul_distrib,Finset.prod_const,Finset.card_univ,Fintype.card_fin]

/-- Given that every surviving clock exceeds the first arrival,
the shifted survivor vector has exactly the original product law
up to the probability of the conditioning event. -/
theorem shifted_survivors {n : ℕ} {r t : ℝ} (hr : 0<r) (ht : 0≤t) :
    ((product n r).restrict {x | ∀ i,t<x i}).map (fun x i ↦ x i-t) =
      (ENNReal.ofReal (exp (-(r*t))))^n • product n r := by
  let _ := isProbabilityMeasure_expMeasure hr
  have : IsFiniteMeasure (((expMeasure r).restrict (Ioi t)).map (fun x ↦ x-t)) := by
    rw [shifted_restrict hr ht]
    exact ⟨by rw [smul_apply,smul_eq_mul]; exact ENNReal.mul_lt_top ENNReal.ofReal_lt_top (measure_lt_top _ _)⟩
  unfold product
  rw [show {x : Fin n→ℝ | ∀ i,t<x i}=univ.pi (fun _ : Fin n ↦ Ioi t) by
    ext x; simp]
  rw [Measure.restrict_pi_pi,Measure.pi_map_pi (f:=fun _ x ↦ x-t) (fun _ ↦ (measurable_id.sub_const t).aemeasurable)]
  simp_rw [shifted_restrict hr ht]
  exact pi_smul_const _ ENNReal.ofReal_ne_top


/-- With a continuous marginal the finite exponential clock sample has
no tied times. -/
theorem clocks_distinct {n : ℕ} {r : ℝ} (hr : 0<r) :
    ∀ᵐ x ∂product n r,Function.Injective x := by
  let _ := isProbabilityMeasure_expMeasure hr
  have hnull : NullSingletonClass (expMeasure r) := by
    rw [TauCeti.Probability.expMeasure_eq_withDensity]
    infer_instance
  have h (i j : Fin n) (hij : i≠j) : ∀ᵐ x ∂product n r,x i≠x j := by
    let μ := product n r
    let _ : IsProbabilityMeasure μ := by unfold μ product; infer_instance
    have hi := (measurePreserving_eval (fun _ : Fin n ↦ expMeasure r) i)
    have hj := (measurePreserving_eval (fun _ : Fin n ↦ expMeasure r) j)
    have hind : IndepFun (fun x : Fin n→ℝ ↦ x i) (fun x ↦ x j) μ :=
      (iIndepFun_pi (μ:=fun _ : Fin n ↦ expMeasure r) (fun _ ↦ aemeasurable_id)).indepFun hij
    have he := hind.map_prod_eq_prod_map_map hi.measurable.aemeasurable hj.measurable.aemeasurable
    change (Measure.pi (fun _ : Fin n ↦ expMeasure r)).map (fun x ↦ (x i,x j)) = _ at he
    dsimp [μ,product] at he
    rw [hi.map_eq,hj.map_eq] at he
    have hp : ∀ᵐ z : ℝ×ℝ ∂(expMeasure r).prod (expMeasure r),z.1≠z.2 := by
      apply (Measure.ae_prod_iff_ae_ae ((measurableSet_eq_fun measurable_fst measurable_snd).compl)).2
      exact ae_of_all _ fun a ↦ ((expMeasure r).ae_ne a).mono fun b h ↦ Ne.symm h
    rw [← he] at hp
    exact ae_of_ae_map (hi.measurable.prodMk hj.measurable).aemeasurable hp
  have hAll : ∀ᵐ x ∂product n r,∀ i j : Fin n,i≠j → x i≠x j := by
    apply ae_all_iff.2
    intro i
    apply ae_all_iff.2
    intro j
    by_cases hij : i=j
    · simp [hij]
    · exact (h i j hij).mono fun _ hx _ ↦ hx
  exact hAll.mono fun x hx i j he ↦ by_contra fun hn ↦ hx i j hn he

def firstSet {n : ℕ} (i : Fin n) : Set (Fin n→ℝ) :=
  {x | ∀ j,j≠i → x i<x j}

theorem firstSet_measurable {n : ℕ} (i : Fin n) : MeasurableSet (firstSet i) := by
  rw [show firstSet i=⋂ j : Fin n,{x | j≠i → x i<x j} by ext x; simp [firstSet]]
  apply MeasurableSet.iInter
  intro j
  by_cases h : j=i
  · simp [h]
  · simpa [h] using measurableSet_lt (measurable_pi_apply i) (measurable_pi_apply j)

theorem firstSet_unique {n : ℕ} {x : Fin n→ℝ} {i j : Fin n}
    (hi : x∈firstSet i) (hj : x∈firstSet j) : i=j := by
  by_contra h
  exact (hi j (Ne.symm h)).not_ge (hj i h).le

/-- All possible first-arrival labels have equal contributions for
a symmetric statistic. This reduces an n-dimensional order-statistic
calculation to one integral on the first-coordinate-minimum region. -/
theorem first_partition {n : ℕ} {r : ℝ} (hr : 0<r)
    (F : (Fin (n+1)→ℝ)→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin (n+1))) x,F (x ∘ e)=F x) :
    (∫⁻ x,F x ∂product (n+1) r)=((n+1:ℕ):ℝ≥0∞)*
      ∫⁻ x in firstSet (0:Fin (n+1)),F x ∂product (n+1) r := by
  classical
  let _ := isProbabilityMeasure_expMeasure hr
  let μ := product (n+1) r
  let A := firstSet (n:=n+1)
  have hsum : ∀ᵐ x ∂μ,F x=∑ i,(A i).indicator F x := by
    filter_upwards [clocks_distinct (n:=n+1) hr] with x hx
    obtain ⟨i,hi,hmin⟩ := Finset.exists_min_image (Finset.univ:Finset (Fin (n+1))) x Finset.univ_nonempty
    have hAi : x∈A i := by
      intro j hj
      exact lt_of_le_of_ne (hmin j (Finset.mem_univ j)) (fun h ↦ hj (hx h).symm)
    symm
    rw [Finset.sum_eq_single i]
    · exact indicator_of_mem hAi _
    · intro j _ hj
      exact indicator_of_notMem (fun h ↦ hj (firstSet_unique h hAi)) _
    · simp
  rw [lintegral_congr_ae hsum,lintegral_finsetSum _ (fun i _ ↦ (hF.indicator (firstSet_measurable i)))]
  simp_rw [lintegral_indicator (firstSet_measurable _)]
  have he (i : Fin (n+1)) : (∫⁻ x in A i,F x ∂μ)=∫⁻ x in A 0,F x ∂μ := by
    let e : Equiv.Perm (Fin (n+1)) := Equiv.swap 0 i
    have hmp : MeasurePreserving (fun x : Fin (n+1)→ℝ ↦ x ∘ e) μ μ := by
      have h := measurePreserving_piCongrLeft (fun _ : Fin (n+1) ↦ expMeasure r) e.symm
      convert h using 1
      ext x j
      simp [MeasurableEquiv.piCongrLeft,Equiv.piCongrLeft]
      all_goals rfl
    rw [← lintegral_indicator (firstSet_measurable i),← lintegral_indicator (firstSet_measurable (0:Fin (n+1)))]
    conv_lhs => rw [← hmp.map_eq,lintegral_map ((hF.indicator (firstSet_measurable i))) hmp.measurable]
    apply lintegral_congr
    intro x
    have hm : (x ∘ e)∈A i ↔ x∈A 0 := by
      constructor
      · intro h j hj
        have hh := h (e j) (fun he ↦ hj (e.injective (he.trans (by simp [e]))))
        simpa [Function.comp_def,e] using hh
      · intro h j hj
        have hh := h (e j) (fun he ↦ hj (e.injective (he.trans (by simp [e]))))
        simpa [Function.comp_def,e] using hh
    by_cases hx : x∈A 0
    · rw [indicator_of_mem hx,indicator_of_mem (hm.mpr hx),hsym]
    · rw [indicator_of_notMem hx,indicator_of_notMem (fun hh ↦ hx (hm.mp hh))]
  change (∑ i, ∫⁻ x in A i,F x ∂μ) = _
  simp_rw [he,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rfl


/-- Multiplying the exponential density by survival of n independent
clocks gives the density of the next race time. -/
theorem tilted_rate {r : ℝ} (hr : 0<r) (n : ℕ)
    (g : ℝ→ℝ≥0∞) (hg : Measurable g) :
    ((n+1:ℕ):ℝ≥0∞)*(∫⁻ t,(ENNReal.ofReal (exp (-(r*t))))^n*g t ∂expMeasure r)=
      ∫⁻ t,g t ∂expMeasure ((n+1:ℕ)*r) := by
  have hpdf (s : ℝ) : Measurable (exponentialPDF s) := (measurable_exponentialPDFReal s).ennreal_ofReal
  rw [TauCeti.Probability.expMeasure_eq_withDensity,TauCeti.Probability.expMeasure_eq_withDensity,
    lintegral_withDensity_eq_lintegral_mul _ (hpdf _) (by fun_prop),
    lintegral_withDensity_eq_lintegral_mul _ (hpdf _) hg,
    ← lintegral_const_mul _ (by fun_prop)]
  apply lintegral_congr
  intro t
  have he : ((n+1:ℕ):ℝ≥0∞)*exponentialPDF r t * (ENNReal.ofReal (exp (-(r*t))))^n =
      exponentialPDF ((n+1:ℕ)*r) t := by
    unfold exponentialPDF exponentialPDFReal gammaPDFReal
    by_cases ht : 0≤t
    · simp only [ite_eq_left ht,rpow_one,Gamma_one,div_one,sub_self,rpow_zero,mul_one]
      rw [← ENNReal.ofReal_pow (exp_pos _).le,← ENNReal.ofReal_natCast,
        ← ENNReal.ofReal_mul (Nat.cast_nonneg _),← ENNReal.ofReal_mul (by positivity)]
      congr 1
      rw [← exp_nat_mul]
      calc
        _ = ((n+1:ℕ):ℝ)*r*(exp (-(r*t))*exp ((n:ℝ)* -(r*t))) := by ring
        _ = _ := by rw [← exp_add,show -(r*t)+(n:ℝ)* -(r*t)= -(((n+1:ℕ):ℝ)*r*t) by push_cast; ring]
    · simp [ht]
  simp only [Pi.mul_apply]
  rw [← he]
  ac_rfl

/-- One exact exponential-race step. The remaining clocks restart
independently at the same rate. This equality is for every measurable
symmetric statistic, not only for a Laplace transform. -/
theorem race_step {n : ℕ} {r : ℝ} (hr : 0<r)
    (F : (Fin (n+1)→ℝ)→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin (n+1))) x,F (x ∘ e)=F x) :
    (∫⁻ x,F x ∂product (n+1) r)=
      ∫⁻ t,∫⁻ y,F (Fin.cons t (fun i ↦ t+y i)) ∂product n r
        ∂expMeasure ((n+1:ℕ)*r) := by
  let _ := isProbabilityMeasure_expMeasure hr
  let _ : IsProbabilityMeasure (product n r) := by unfold product; infer_instance
  let A := firstSet (0:Fin (n+1))
  let G (p : ℝ×(Fin n→ℝ)) := A.indicator F (Fin.cons p.1 p.2)
  have hG : Measurable G := (hF.indicator (firstSet_measurable _)).comp_finCons
  have hmp := (measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ expMeasure r) 0).symm
  have hprod : (∫⁻ x in A,F x ∂product (n+1) r)=
      ∫⁻ p,G p ∂(expMeasure r).prod (product n r) := by
    rw [← lintegral_indicator (firstSet_measurable _)]
    have h := hmp.lintegral_map_equiv (A.indicator F) _
    simpa [product,G,MeasurableEquiv.piFinSuccAbove_zero_symm_apply_eq_cons] using h
  have hinner (t : ℝ) (ht : 0≤t) : (∫⁻ y,G (t,y) ∂product n r)=
      (ENNReal.ofReal (exp (-(r*t))))^n*∫⁻ y,F (Fin.cons t (fun i ↦ t+y i)) ∂product n r := by
    let B : Set (Fin n→ℝ) := {y | ∀ i,t<y i}
    have hB : MeasurableSet B := by
      rw [show B=⋂ i : Fin n,{y | t<y i} by ext y; simp [B]]
      exact MeasurableSet.iInter fun i ↦ measurableSet_lt measurable_const (measurable_pi_apply i)
    have he : (∫⁻ y,G (t,y) ∂product n r)=∫⁻ y in B,F (Fin.cons t y) ∂product n r := by
      rw [← lintegral_indicator hB]
      apply lintegral_congr
      intro y
      have hmem : Fin.cons t y∈A ↔ y∈B := by
        let z : Fin (n+1)→ℝ := Fin.cons t y
        change (∀ j,j≠0 → z 0<z j) ↔ ∀ i,t<y i
        constructor
        · intro h i
          simpa [z] using h i.succ (Fin.succ_ne_zero i)
        · intro h j hj
          cases j using Fin.cases with
          | zero => exact (hj rfl).elim
          | succ i => simpa [z] using h i
      by_cases hy : y∈B
      · simp only [G,indicator_of_mem hy,indicator_of_mem (hmem.mpr hy)]
      · simp only [G,indicator_of_notMem hy,indicator_of_notMem (fun h ↦ hy (hmem.mp h))]
    rw [he]
    let f (y : Fin n→ℝ) := F (Fin.cons t (fun i ↦ t+y i))
    have hf : Measurable f := hF.comp_finCons.comp (measurable_const.prodMk (Measurable.of_eval fun i ↦ measurable_const.add (measurable_pi_apply i)))
    have hsub : Measurable (fun y : Fin n→ℝ ↦ fun i ↦ y i-t) :=
      Measurable.of_eval fun i ↦ (show Measurable (fun y : Fin n→ℝ ↦ y i) from measurable_pi_apply i).sub_const t
    have hmap := shifted_survivors (n:=n) hr ht
    have hh := congrArg (fun μ : Measure (Fin n→ℝ) ↦ ∫⁻ y,f y ∂μ) hmap
    rw [lintegral_map hf hsub,lintegral_smul_measure] at hh
    convert hh using 2
    ext i
    simp [f]
  have hG' : Measurable (fun p : ℝ×(Fin n→ℝ) ↦ F (Fin.cons p.1 (fun i ↦ p.1+p.2 i))) :=
    hF.comp_finCons.comp (measurable_fst.prodMk (Measurable.of_eval fun i ↦ measurable_fst.add ((measurable_pi_apply i).comp measurable_snd)))
  have hM : Measurable (fun t ↦ ∫⁻ y,F (Fin.cons t (fun i ↦ t+y i)) ∂product n r) :=
    hG'.lintegral_prod_right'
  have hAE : ∀ᵐ t ∂expMeasure r,0≤t :=
    (ae_pos_of_hasLaw_expMeasure (HasLaw.id (μ:=expMeasure r))).mono fun _ h ↦ h.le
  rw [first_partition hr F hF hsym,hprod,lintegral_prod G hG.aemeasurable]
  rw [lintegral_congr_ae (hAE.mono fun t ht ↦ hinner t ht)]
  exact tilted_rate hr n _ hM


/-- Ordered race times driven by independent rate-one gaps. Their
successive rates are n*r,(n-1)*r,...,r. -/
noncomputable def arrivals : (n : ℕ) → ℝ → (Fin n→ℝ) → (Fin n→ℝ)
  | 0,_,_ => Fin.elim0
  | n+1,r,x =>
    let t := x 0/(((n+1:ℕ):ℝ)*r)
    Fin.cons t (fun i ↦ t+arrivals n r (fun j ↦ x j.succ) i)

theorem arrivals_measurable (n : ℕ) (r : ℝ) : Measurable (arrivals n r) := by
  induction n with
  | zero => exact Measurable.of_eval fun i ↦ Fin.elim0 i
  | succ n ih =>
    apply Measurable.of_eval
    intro i
    cases i using Fin.cases with
    | zero =>
      simp only [arrivals,Fin.cons_zero]
      exact (show Measurable (fun x : Fin (n+1)→ℝ ↦ x 0) from measurable_pi_apply 0).div_const _
    | succ i =>
      simp only [arrivals,Fin.cons_succ]
      exact ((show Measurable (fun x : Fin (n+1)→ℝ ↦ x 0) from measurable_pi_apply 0).div_const _).add
        ((measurable_pi_apply i).comp (ih.comp (Measurable.of_eval fun j ↦ measurable_pi_apply j.succ)))

theorem cons_sym {n : ℕ} {F : (Fin (n+1)→ℝ)→ℝ≥0∞}
    (hsym : ∀ (e : Equiv.Perm (Fin (n+1))) x,F (x ∘ e)=F x)
    (t : ℝ) (e : Equiv.Perm (Fin n)) (y : Fin n→ℝ) :
    F (Fin.cons t (fun i ↦ t+(y ∘ e) i))=F (Fin.cons t (fun i ↦ t+y i)) := by
  let E := Equiv.Perm.decomposeFin.symm (0,e)
  rw [← hsym E (Fin.cons t (fun i ↦ t+y i))]
  congr 1
  ext i
  cases i using Fin.cases with
  | zero => simp [E,Equiv.Perm.decomposeFin_symm_apply_zero]
  | succ i => simp [E,Equiv.Perm.decomposeFin_symm_apply_succ]

/-- Exact finite-sample equality in law for every symmetric observable
of iid exponential marks and the decreasing-rate race. -/
theorem arrivals_lintegral (n : ℕ) {r : ℝ} (hr : 0<r)
    (F : (Fin n→ℝ)→ℝ≥0∞) (hF : Measurable F)
    (hsym : ∀ (e : Equiv.Perm (Fin n)) x,F (x ∘ e)=F x) :
    (∫⁻ x,F (arrivals n r x) ∂product n 1)=∫⁻ x,F x ∂product n r := by
  induction n with
  | zero =>
    have he (s : ℝ) (hs : 0<s) : product 0 s=Measure.dirac (fun i : Fin 0 ↦ Fin.elim0 i) := by
      let _ := isProbabilityMeasure_expMeasure hs
      unfold product
      apply Measure.pi_eq
      intro S hS
      simp
    rw [he 1 one_pos,he r hr]
    simp [arrivals]
  | succ n ih =>
    let _ := isProbabilityMeasure_expMeasure (r:=1) one_pos
    let _ := isProbabilityMeasure_expMeasure hr
    let _ : IsProbabilityMeasure (product n 1) := by unfold product; infer_instance
    let _ : IsProbabilityMeasure (product n r) := by unfold product; infer_instance
    let a := ((n+1:ℕ):ℝ)*r
    have ha : 0<a := by dsimp [a]; positivity
    let H (t : ℝ) (y : Fin n→ℝ) := F (Fin.cons t (fun i ↦ t+y i))
    have hH : Measurable (fun p : ℝ×(Fin n→ℝ) ↦ H p.1 p.2) :=
      hF.comp_finCons.comp (measurable_fst.prodMk (Measurable.of_eval fun i ↦
        measurable_fst.add ((measurable_pi_apply i).comp measurable_snd)))
    have hpart := (measurePreserving_piFinSuccAbove (fun _ : Fin (n+1) ↦ expMeasure 1) 0).symm
    have he : (∫⁻ x,F (arrivals (n+1) r x) ∂product (n+1) 1)=
        ∫⁻ p : ℝ×(Fin n→ℝ),H (p.1/a) (arrivals n r p.2) ∂(expMeasure 1).prod (product n 1) := by
      have h := hpart.lintegral_map_equiv (fun x ↦ F (arrivals (n+1) r x)) _
      change _=∫⁻ p,_ ∂(expMeasure 1).prod (product n 1)
      rw [show (∫⁻ x,F (arrivals (n+1) r x) ∂product (n+1) 1)=_ from h]
      apply lintegral_congr
      rintro ⟨t,y⟩
      rw [MeasurableEquiv.piFinSuccAbove_zero_symm_apply_eq_cons]
      simp [arrivals,H,a]
    have hm : Measurable (fun p : ℝ×(Fin n→ℝ) ↦ H (p.1/a) (arrivals n r p.2)) :=
      hH.comp ((measurable_fst.div_const a).prodMk ((arrivals_measurable n r).comp measurable_snd))
    rw [he,lintegral_prod _ hm.aemeasurable]
    have hinner (t : ℝ) : (∫⁻ y,H t (arrivals n r y) ∂product n 1)=∫⁻ y,H t y ∂product n r :=
      ih (H t) (hH.comp (measurable_const.prodMk measurable_id)) (cons_sym hsym t)
    simp_rw [hinner]
    let g (t : ℝ) := ∫⁻ y,H t y ∂product n r
    have hg : Measurable g := hH.lintegral_prod_right'
    have hmap : (expMeasure 1).map (fun t ↦ t/a)=expMeasure a := by
      convert expMeasure_map_const_mul (r:=1) (c:=1/a) (one_div_pos.mpr ha) using 2
      · ext t; ring
      · field_simp [ha.ne']
    change (∫⁻ t,g (t/a) ∂expMeasure 1)=_
    rw [← lintegral_map hg (show Measurable (fun t : ℝ ↦ t/a) by fun_prop),hmap]
    exact (race_step hr F hF hsym).symm


theorem arrivals_sum (n : ℕ) (r : ℝ) (x : Fin n→ℝ) (i : Fin n) :
    arrivals n r x i=∑ j : Fin n,if j ≤ i then x j/(((n-j.val:ℕ):ℝ)*r) else 0 := by
  induction n with
  | zero => exact Fin.elim0 i
  | succ n ih =>
    rw [Fin.sum_univ_succ]
    cases i using Fin.cases with
    | zero =>
      simp [arrivals]
    | succ i =>
      simp only [arrivals,Fin.cons_succ,Fin.zero_le,ite_true,Fin.val_zero,Nat.sub_zero,Fin.succ_le_succ_iff,Fin.val_succ]
      rw [ih]
      congr 1
      apply Finset.sum_congr rfl
      intro j _
      rw [show n+1-(j.val+1)=n-j.val by omega]

#print axioms arrivals_sum
#print axioms arrivals_lintegral
#print axioms race_step
#print axioms first_partition
#print axioms shifted_survivors
end Asymptotics.Twopiece4ExponentialRace
