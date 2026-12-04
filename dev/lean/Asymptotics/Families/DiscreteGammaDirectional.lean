module

public import Asymptotics.Families.DiscreteGammaIdentification
public import Asymptotics.Families.DiscreteGammaConfinement
import all Asymptotics.Families.Gamma
import all Asymptotics.Families.DiscreteGammaRegular
import all UnivariateML.Family.AllFreeDGamma

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.DiscreteGamma

open UnivariateML.Discrete3DGamma UnivariateML.AllFreeDGamma

@[expose] def physicalCell (k : ℕ) : Set ℝ := Ioc (k:ℝ) ((k:ℝ)+1)

theorem cell_fixed_integral_all {a r : ℝ} (ha : 0 < a) (hr : 0 < r) (k : ℕ) :
    cellProb a r k=∫ x in physicalCell k,gammaPDFReal a r x := by
  rw [UnivariateML.AllFreeDGamma.cell_integral ha hr,← intervalIntegral.integral_of_le (mul_le_mul_of_nonneg_right
    (by linarith : (k:ℝ) ≤ (k:ℝ)+1) hr.le),← intervalIntegral.smul_integral_comp_mul_right]
  rw [smul_eq_mul,← intervalIntegral.integral_const_mul,physicalCell,
    ← intervalIntegral.integral_of_le (by linarith : (k:ℝ) ≤ (k:ℝ)+1)]
  apply intervalIntegral.integral_congr_ae'
  · apply ae_of_all
    intro x hx
    exact scaled_gammaPDF hr ((Nat.cast_nonneg k).trans_lt hx.1)
  · apply ae_of_all
    intro x hx
    exfalso
    linarith [hx.1,hx.2]
theorem physicalCell_mass {p : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    gammaMeasure p.1 p.2 (physicalCell k)=ENNReal.ofReal (cellProb p.1 p.2 k) := by
  have hi : Integrable (gammaPDFReal p.1 p.2) := by
    apply Integrable.of_integral_ne_zero
    have h := lintegral_gammaPDF_eq_one hp.1 hp.2
    change (∫⁻ x, ENNReal.ofReal (gammaPDFReal p.1 p.2 x))=1 at h
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ (gammaPDFReal_nonneg hp.1 hp.2))
      (measurable_gammaPDFReal _ _).aestronglyMeasurable,h,ENNReal.toReal_one]
    norm_num
  rw [cell_fixed_integral_all hp.1 hp.2 k,gammaMeasure]
  change (volume.withDensity (fun x ↦ ENNReal.ofReal (gammaPDFReal p.1 p.2 x))) (physicalCell k)=_
  rw [withDensity_apply _ (show MeasurableSet (physicalCell k) from measurableSet_Ioc)]
  exact (ofReal_integral_eq_lintegral_ofReal hi.integrableOn
    (ae_of_all _ (gammaPDFReal_nonneg hp.1 hp.2))).symm

/-- Restrict the gamma exponential tilt to a fixed count cell.
The same full gamma partition function normalizes every cell. -/
theorem cell_exponential_tilt {p h : Param} (hp : p ∈ jointDomain) {t : ℝ}
    (ht : p+t • h ∈ jointDomain) (k : ℕ) :
    (∫ x in physicalCell k,Real.exp (t*Asymptotics.Gamma.directionStatistic h x)
      ∂gammaMeasure p.1 p.2) =
      Real.exp (Asymptotics.Gamma.logPartition (p+t • h)-Asymptotics.Gamma.logPartition p)*
        cellProb (p+t • h).1 (p+t • h).2 k := by
  let q := p+t • h
  let C := Real.exp (Asymptotics.Gamma.logPartition q-Asymptotics.Gamma.logPartition p)
  rw [gammaMeasure]
  change (∫ x in physicalCell k, Real.exp (t*Asymptotics.Gamma.directionStatistic h x) ∂(volume.withDensity (fun x ↦ ENNReal.ofReal (gammaPDFReal p.1 p.2 x)))) = _
  rw [setIntegral_withDensity_eq_setIntegral_toReal_smul
    (measurable_gammaPDFReal _ _).ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)
    _ (show MeasurableSet (physicalCell k) from measurableSet_Ioc),cell_fixed_integral_all ht.1 ht.2 k,← integral_const_mul]
  apply setIntegral_congr_fun (show MeasurableSet (physicalCell k) from measurableSet_Ioc)
  intro x hx
  have hx0 : 0 < x := (Nat.cast_nonneg _).trans_lt hx.1
  change (ENNReal.ofReal (gammaPDFReal p.1 p.2 x)).toReal •
    Real.exp (t*Asymptotics.Gamma.directionStatistic h x) = C*gammaPDFReal q.1 q.2 x
  rw [ENNReal.toReal_ofReal (gammaPDFReal_nonneg hp.1 hp.2 _),smul_eq_mul,
    Asymptotics.Gamma.gammaPDFReal_eq_exp hp hx0,Asymptotics.Gamma.gammaPDFReal_eq_exp ht hx0,
    ← Real.exp_add]
  unfold C
  rw [← Real.exp_add]
  congr 1
  dsimp [q,Asymptotics.Gamma.directionStatistic]
  ring

/-- The full and restricted log partition functions split the ordinary
joint cell log likelihood along every parameter direction. -/
theorem cell_cgf_eventuallyEq {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    cgf (Asymptotics.Gamma.directionStatistic h) ((gammaMeasure p.1 p.2).restrict (physicalCell k))
      =ᶠ[𝓝 0] fun t : ℝ ↦ jointLog k (p+t • h)+
        (Asymptotics.Gamma.logPartition (p+t • h)-Asymptotics.Gamma.logPartition p) := by
  have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
  have hn : ∀ᶠ t : ℝ in 𝓝 0,p+t • h ∈ jointDomain :=
    (ho.preimage (by fun_prop : Continuous (fun t : ℝ ↦ p+t • h))).mem_nhds (by simpa using hp)
  filter_upwards [hn] with t ht
  rw [cgf,mgf,cell_exponential_tilt hp ht k,
    Real.log_mul (Real.exp_pos _).ne' (cell_positive ht.1 ht.2 k).ne',Real.log_exp,jointLog]
  ring

/-- The restricted moment-generating function is finite in a
neighborhood of zero. -/
theorem cell_exp_interior {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    0 ∈ interior (integrableExpSet (Asymptotics.Gamma.directionStatistic h)
      ((gammaMeasure p.1 p.2).restrict (physicalCell k))) := by
  have ho : IsOpen jointDomain := isOpen_Ioi.prod isOpen_Ioi
  have hn : ∀ᶠ t : ℝ in 𝓝 0,p+t • h ∈ jointDomain :=
    (ho.preimage (by fun_prop : Continuous (fun t : ℝ ↦ p+t • h))).mem_nhds (by simpa using hp)
  apply mem_interior_iff_mem_nhds.mpr
  exact hn.mono fun t ht ↦ (Asymptotics.Gamma.gamma_exponential_tilt hp ht).1.integrableOn

/-- Joint directional second derivative, including the mixed shape/rate
term by taking arbitrary directions. It is the conditional variance
minus the unconditional gamma variance. -/
theorem cell_directional_moments {p h : Param} (hp : p ∈ jointDomain) (k : ℕ) :
    let ν := gammaMeasure p.1 p.2
    let ρ := ν.restrict (physicalCell k)
    let T := Asymptotics.Gamma.directionStatistic h
    let m := (∫ x,T x ∂ρ)/ρ.real univ
    deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0 =
        m-(∫ x,T x ∂ν) ∧
      iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0 =
        (∫ x,(T x-m)^2 ∂ρ)/ρ.real univ - Var[T;ν] := by
  dsimp only
  let ν := gammaMeasure p.1 p.2
  let ρ := ν.restrict (physicalCell k)
  let T := Asymptotics.Gamma.directionStatistic h
  let A := fun t : ℝ ↦ Asymptotics.Gamma.logPartition (p+t • h)
  let c := Asymptotics.Gamma.logPartition p
  have hi := cell_exp_interior (p:=p) (h:=h) hp k
  have hc := cell_cgf_eventuallyEq (p:=p) (h:=h) hp k
  have he : (fun t : ℝ ↦ jointLog k (p+t • h)) =ᶠ[𝓝 0]
      (fun t : ℝ ↦ cgf T ρ t-(A t-c)) := by
    filter_upwards [hc] with t ht
    change cgf T ρ t=jointLog k (p+t • h)+(A t-c) at ht
    linarith
  have ha : AnalyticAt ℝ A 0 :=
    Asymptotics.Gamma.analyticAt_partition_line (p:=p) (h:=h)
      (t:=0) (by simpa only [zero_smul,add_zero] using (show p ∈ UnivariateML.Gamma.domain from hp))
  have h2 : ContDiffAt ℝ 2 A 0 := ha.contDiffAt
  have hC : ContDiffAt ℝ 2 (cgf T ρ) 0 := (analyticAt_cgf hi).contDiffAt
  have hA : ContDiffAt ℝ 2 (fun t ↦ A t-c) 0 := h2.sub contDiffAt_const
  have hd := Asymptotics.Gamma.directional_partition_moments hp h
  have hfirst := he.deriv_eq
  change deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0 = deriv (cgf T ρ - (fun t ↦ A t-c)) 0 at hfirst
  rw [deriv_sub (hC.differentiableAt (by norm_num)) (hA.differentiableAt (by norm_num)),
    deriv_sub_const,deriv_cgf_zero hi,hd.2.1] at hfirst
  refine ⟨hfirst,?_⟩
  have hsecond := he.iteratedDeriv_eq 2
  change iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0 =
    iteratedDeriv 2 (cgf T ρ - (fun t ↦ A t-c)) 0 at hsecond
  rw [iteratedDeriv_sub hC hA] at hsecond
  have hconst : iteratedDeriv 2 (fun t ↦ A t-c) 0 = iteratedDeriv 2 A 0 := by
    simp only [show (2:ℕ)=1+1 by rfl,iteratedDeriv_succ,iteratedDeriv_zero]
    have heq : deriv (fun t ↦ A t-c) = deriv A := funext fun t ↦ deriv_sub_const c
    rw [heq]
  rw [hconst,hd.2.2,iteratedDeriv_two_cgf_eq_integral hi,deriv_cgf_zero hi] at hsecond
  have hm : mgf T ρ 0 = ρ.real univ := by simp [mgf,measureReal_def]
  rw [hm] at hsecond
  simp only [zero_mul,Real.exp_zero,mul_one] at hsecond
  exact hsecond

/-- Physical (unscaled) cells are a partition under the original
shape/rate gamma law. -/
noncomputable def physicalPartition {p : Param} (hp : p ∈ jointDomain) :
    CellPartition.Partition (gammaMeasure p.1 p.2) (law p.1 p.2) := by
  let S := physicalCell
  have hd : Pairwise (fun i j ↦ Disjoint (S i) (S j)) := by
    intro i j hij
    rw [Set.disjoint_left]
    intro z hi hj
    change (i:ℝ)<z ∧ z≤(i:ℝ)+1 at hi
    change (j:ℝ)<z ∧ z≤(j:ℝ)+1 at hj
    rcases lt_or_gt_of_ne hij with h|h
    · have hh : (i:ℝ)+1 ≤ j := by exact_mod_cast h
      linarith [hi.2,hj.1]
    · have hh : (j:ℝ)+1 ≤ i := by exact_mod_cast h
      linarith [hi.1,hj.2]
  have hu : ⋃ k,S k=Ioi 0 := by
    ext z
    simp only [mem_iUnion,mem_Ioi]
    constructor
    · rintro ⟨k,hk⟩
      exact (Nat.cast_nonneg k).trans_lt hk.1
    · intro hz
      have hc : 0<⌈z⌉₊ := Nat.ceil_pos.mpr hz
      refine ⟨⌈z⌉₊-1,?_⟩
      have hh : ((⌈z⌉₊-1:ℕ):ℝ)=(⌈z⌉₊:ℝ)-1 := by
        rw [Nat.cast_sub (by omega)]; norm_num
      change ((⌈z⌉₊-1:ℕ):ℝ)<z ∧ z≤((⌈z⌉₊-1:ℕ):ℝ)+1
      rw [hh]
      exact ⟨by linarith [Nat.ceil_lt_add_one hz.le],by linarith [Nat.le_ceil z]⟩
  refine { cell := S
           measurable_cell := fun _ ↦ measurableSet_Ioc
           disjoint_cell := hd
           cover := ?_
           mass := ?_
           mass_pos := ?_ }
  · rw [hu]
    exact Measure.restrict_eq_self_of_ae_mem (Asymptotics.Gamma.gamma_ae_pos p.1 p.2)
  · intro k
    rw [law_cell,physicalCell_mass hp]
  · intro k
    rw [physicalCell_mass hp]
    exact ENNReal.ofReal_pos.mpr (cell_positive hp.1 hp.2 k)

/-- Integrate the actual joint directional second derivative under the
count law. Conditional variance decomposition gives the information
identity in every physical parameter direction. -/
theorem cell_directional_information {p h : Param} (hp : p ∈ jointDomain) :
    Integrable (fun k ↦ iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0)
      (law p.1 p.2) ∧
    (∫ k,iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0 ∂law p.1 p.2) =
      -Var[fun k ↦ deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0;law p.1 p.2] := by
  let ν := gammaMeasure p.1 p.2
  let := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  let := law_probability hp.1 hp.2
  let C := physicalPartition hp
  let T := Asymptotics.Gamma.directionStatistic h
  let M := ∫ x,T x ∂ν
  let V := ∫ x,(T x)^2 ∂ν
  let m := C.average T
  let q := C.average (fun x ↦ (T x)^2)
  have hi := (Asymptotics.Gamma.directional_partition_moments hp h).1
  have hm : MemLp m 2 (law p.1 p.2) := C.average_memLp hi
  have hq : Integrable q (law p.1 p.2) := C.average_integrable hi.integrable_sq
  have hmi := hm.integrable (by norm_num)
  have hmass : (∫ k,m k ∂law p.1 p.2)=M := C.average_integral (hi.integrable (by norm_num))
  have hqmass : (∫ k,q k ∂law p.1 p.2)=V := C.average_integral hi.integrable_sq
  have hscore : (fun k ↦ deriv (fun t : ℝ ↦ jointLog k (p+t • h)) 0)=fun k ↦ m k-M := by
    funext k
    have H := (cell_directional_moments (p:=p) (h:=h) hp k).1
    have he : ((ν.restrict (physicalCell k)).real univ)=ν.real (physicalCell k) := by
      simp [measureReal_def]
    rw [he] at H
    exact H
  have hcurv : (fun k ↦ iteratedDeriv 2 (fun t : ℝ ↦ jointLog k (p+t • h)) 0)=
      fun k ↦ q k-(m k)^2-Var[T;ν] := by
    funext k
    have H := (cell_directional_moments (p:=p) (h:=h) hp k).2
    have he : ((ν.restrict (physicalCell k)).real univ)=ν.real (physicalCell k) := by
      simp [measureReal_def]
    rw [he] at H
    change _ = (∫ x in physicalCell k,(T x-m k)^2 ∂ν)/ν.real (physicalCell k)-Var[T;ν] at H
    rw [H]
    congr 1
    let ρ := ν.restrict (physicalCell k)
    have hT : (∫ x,(T x-m k)^2 ∂ρ) =
        (∫ x,(T x)^2 ∂ρ)-2*m k*(∫ x,T x ∂ρ)+(m k)^2*ρ.real univ := by
      have heq : (fun x ↦ (T x-m k)^2) =
          fun x ↦ (T x)^2-(2*m k)*T x+(m k)^2 := by funext x; ring
      rw [heq]
      have hA : (∫ x,T x^2-(2*m k)*T x+(m k)^2 ∂ρ) =
          (∫ x,T x^2-(2*m k)*T x ∂ρ)+(∫ _ : ℝ,(m k)^2 ∂ρ) :=
        integral_add (μ:=ρ) (hi.integrable_sq.sub ((hi.integrable (by norm_num)).const_mul _)).integrableOn
          (integrable_const _)
      have hB : (∫ x,T x^2-(2*m k)*T x ∂ρ) =
          (∫ x,T x^2 ∂ρ)-(∫ x,(2*m k)*T x ∂ρ) :=
        integral_sub (μ:=ρ) hi.integrable_sq.integrableOn
          ((hi.integrable (by norm_num)).const_mul _).integrableOn
      rw [hA,hB,integral_const_mul,integral_const,smul_eq_mul]
      ring
    change (∫ x,(T x-m k)^2 ∂ρ)/_ = q k-(m k)^2
    rw [hT]
    change _ = _
    unfold ρ
    rw [he]
    unfold q m CellPartition.Partition.average
    change ((∫ x in physicalCell k, T x^2 ∂ν)-2*((∫ x in physicalCell k,T x ∂ν)/ν.real (physicalCell k))*(∫ x in physicalCell k,T x ∂ν)+((∫ x in physicalCell k,T x ∂ν)/ν.real (physicalCell k))^2*ν.real (physicalCell k))/ν.real (physicalCell k) = (∫ x in physicalCell k,T x^2 ∂ν)/ν.real (physicalCell k)-((∫ x in physicalCell k,T x ∂ν)/ν.real (physicalCell k))^2
    have hpos := C.mass_real_pos k
    have hp' : 0 < ν.real (physicalCell k) := hpos
    field_simp [hp'.ne']
    ring
  rw [hcurv,hscore]
  refine ⟨(hq.sub hm.integrable_sq).sub (integrable_const _),?_⟩
  have hA : (∫ k,q k-(m k)^2-Var[T;ν] ∂law p.1 p.2) =
      (∫ k,q k-(m k)^2 ∂law p.1 p.2) - ∫ _ : ℕ,Var[T;ν] ∂law p.1 p.2 :=
    integral_sub (hq.sub hm.integrable_sq) (integrable_const _)
  have hB : (∫ k,q k-(m k)^2 ∂law p.1 p.2) =
      (∫ k,q k ∂law p.1 p.2) - ∫ k,(m k)^2 ∂law p.1 p.2 :=
    integral_sub hq hm.integrable_sq
  rw [hA,hB,hqmass,integral_const,probReal_univ,one_smul,variance_eq_sub hi]
  have hs : MemLp (fun k ↦ m k-M) 2 (law p.1 p.2) := hm.sub (memLp_const _)
  rw [variance_eq_sub hs,integral_sub hmi (integrable_const _),hmass,integral_const,probReal_univ,one_smul,sub_self]
  have he : (fun k ↦ (m k-M)^2)=fun k ↦ (m k)^2-(2*M)*m k+M^2 := by funext k; ring
  simp only [Pi.pow_apply]
  rw [he]
  have hA' : (∫ k,(m k)^2-(2*M)*m k+M^2 ∂law p.1 p.2) =
      (∫ k,(m k)^2-(2*M)*m k ∂law p.1 p.2) + ∫ _ : ℕ,M^2 ∂law p.1 p.2 :=
    integral_add (hm.integrable_sq.sub (hmi.const_mul _)) (integrable_const _)
  have hB' : (∫ k,(m k)^2-(2*M)*m k ∂law p.1 p.2) =
      (∫ k,(m k)^2 ∂law p.1 p.2) - ∫ k,(2*M)*m k ∂law p.1 p.2 :=
    integral_sub hm.integrable_sq (hmi.const_mul _)
  rw [hA',hB',integral_const_mul,hmass,integral_const,probReal_univ,one_smul]
  change V - _ - (V-M^2) = _
  ring

end Asymptotics.DiscreteGamma

end
