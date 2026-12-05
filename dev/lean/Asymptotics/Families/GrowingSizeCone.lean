module

import all Asymptotics.Lattice.Atom
public import Asymptotics.Families.GrowingSizeTopology
public import Asymptotics.Families.CMBCells2
public import Asymptotics.Families.CMPAtoms
import all UnivariateML.Family.CMP
import all Asymptotics.Families.CMPAtoms
public import Asymptotics.ExpFamily.Families.Cmp
public import Asymptotics.Lattice.CountLaw
public import Asymptotics.Families.FaceHessianCommon
public import Asymptotics.Families.DiscreteCommon
import all Asymptotics.Families.DiscreteGrowingSizeFace
import Mathlib.Algebra.Order.Floor.Semiring
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.DiscreteGrowingSizeFace

noncomputable section

open Face

/-- Rounding the sample-size-scaled inverse-size coordinate downward
costs at most its square divided by the dilation factor. -/
theorem rounded_inverse {s b : ℝ} (hs : 0<s) (hb : 0≤b) :
    ∃ t∈inverseSize, 0≤s*t ∧ s*t≤b ∧ b-s*t≤b^2/s := by
  rcases hb.lt_or_eq with hb|hb
  · let N := ⌈s/b⌉₊
    have hN₁ : s/b≤(N:ℝ) := Nat.le_ceil _
    have hN₂ : (N:ℝ)<s/b+1 := Nat.ceil_lt_add_one (div_nonneg hs.le hb.le)
    have hN : 0<(N:ℝ) := (div_pos hs hb).trans_le hN₁
    have hN' : 0<N := by exact_mod_cast hN
    refine ⟨(N:ℝ)⁻¹,Or.inr ⟨N,hN',rfl⟩,by positivity,?_,?_⟩
    · rw [← div_eq_mul_inv]
      exact (div_le_iff₀ hN).mpr ((div_le_iff₀ hb).mp hN₁ |>.trans_eq (mul_comm _ _))
    · rw [← div_eq_mul_inv]
      have h₁ : b*(N:ℝ)-s≤b := by
        have h := (lt_div_iff₀ hb).mp (show (N:ℝ)-1<s/b by linarith)
        nlinarith
      have h₂ : s≤b*(N:ℝ) := by nlinarith [(div_le_iff₀ hb).mp hN₁]
      apply (le_div_iff₀ hs).mpr
      apply (le_of_eq_of_le (b:=((b*(N:ℝ)-s)*s)/(N:ℝ))) (by field_simp <;> ring)
      apply (div_le_iff₀ hN).mpr
      nlinarith [mul_le_mul_of_nonneg_right h₁ hs.le,mul_le_mul_of_nonneg_left h₂ hb.le]
  · subst b
    exact ⟨0,Or.inl rfl,by simp,by simp,by simp⟩

abbrev V := EuclideanSpace ℝ (Fin 2)

def latticeDomain : Set V := {p | p 1∈inverseSize}
def halfspace : Set V := {p | 0≤p 1}

theorem lattice_nonneg {p : V} (hp : p∈latticeDomain) : 0≤p 1 := by
  rcases hp with h|⟨n,hn,h⟩
  · rw [h]
  · rw [h]
    positivity

theorem local_subset_halfspace {p : V} (hp : p 1=0) (n : ℕ) :
    localDomain latticeDomain p n⊆halfspace := by
  intro z hz
  have h := lattice_nonneg (show localMap p n z∈latticeDomain from hz)
  change 0≤p 1+(scale n)⁻¹*z 1 at h
  rw [hp,zero_add] at h
  exact nonneg_of_mul_nonneg_right h (inv_pos.mpr (scale_pos n))

theorem lattice_recovers {p : V} (hp : p 1=0) :
    Recovers (localDomain latticeDomain p) halfspace := by
  have hs : Tendsto scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (scale_eq hn).symm
  intro R ε hε
  filter_upwards [hs.eventually (eventually_gt_atTop ((max 1 R)^2/ε))] with n hn
  intro b hb hR
  have hb1 : 0≤b 1 := hb
  let S := scale n
  obtain ⟨t,ht,hst,hbt,herr⟩ := rounded_inverse (scale_pos n) hb1
  let x : V := !₂[b 0,S*t]
  have hx : x∈localDomain latticeDomain p n := by
    change p 1+(scale n)⁻¹*(x 1)∈inverseSize
    rw [hp,zero_add]
    change S⁻¹*(S*t)∈inverseSize
    rw [← mul_assoc,inv_mul_cancel₀ (scale_pos n).ne',one_mul]
    exact ht
  refine ⟨x,hx,?_⟩
  have he : ‖x-b‖=b 1-S*t := by
    have he' : ‖x-b‖^2=(b 1-S*t)^2 := by
      rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
      change ‖b 0-b 0‖^2+‖S*t-b 1‖^2=_
      simp [Real.norm_eq_abs,sq_abs]
      ring
    nlinarith [norm_nonneg (x-b),sub_nonneg.mpr hbt]
  rw [he]
  have hbR : b 1≤max 1 R := (by
    rw [← Real.norm_of_nonneg hb1]
    exact PiLp.norm_apply_le b 1 : b 1≤‖b‖).trans (hR.trans (le_max_right _ _))
  have hh : (b 1)^2≤(max 1 R)^2 := pow_le_pow_left₀ hb1 hbR 2
  exact herr.trans_lt ((div_le_div_of_nonneg_right hh (scale_pos n).le).trans_lt
    ((div_lt_iff₀ (scale_pos n)).mpr (by nlinarith [(div_lt_iff₀ hε).mp hn])))

open FaceHessianCommon

theorem halfspace_closed : IsClosed halfspace :=
  isClosed_le continuous_const (PiLp.continuous_apply 2 _ 1)
theorem halfspace_convex : Convex ℝ halfspace := coordinateDomain_convex 1
theorem halfspace_zero : (0:V)∈halfspace := by change (0:ℝ)≤0; exact le_rfl

variable {Ω Ω' X : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω'] [MeasurableSpace X]
  {P : Measure Ω} {Q : Measure Ω'} [IsProbabilityMeasure P] [IsProbabilityMeasure Q]
  {ν : Measure X}

/-- The actual inverse-integer lattice has the same root-N quadratic
projection as the halfspace, whenever the local expansion and tightness
hold on its feasible points. No connected chart or artificial continuous
size fit is assumed. -/
theorem lattice_local_limit {p : V} (hp : p 1=0)
    {J : V→L[ℝ]V} (H : Information J)
    {U m : ℕ→Ω→V} {Z : Ω'→V} {A : ℕ→Ω→V→ℝ}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain latticeDomain p) A J U)
    (hmin : Tendsto (fun n ↦ P {w | ¬(m n w∈localDomain latticeDomain p n ∧
      IsMinOn (A n w) (localDomain latticeDomain p n) (m n w))}) atTop (𝓝 0))
    (hloc : BoundedInProbability P m) (hmeas : ∀ n, AEMeasurable (m n) P) :
    let b := argmax halfspace_closed halfspace_zero H
    TendstoInDistribution m atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInMeasure P (fun n w ↦ A n w (m n w)-criterion J (U n w) (b (U n w)))
      atTop (fun _ ↦ 0) := by
  have hb := (argmax_lipschitz halfspace_closed halfspace_convex halfspace_zero H).continuous
  obtain ⟨he,hv⟩ := compare halfspace_closed halfspace_convex halfspace_zero H
    (local_subset_halfspace hp) (lattice_recovers hp)
    (boundedInProbability_of_limit hCLT) hexp hmin hloc
  exact ⟨limit_of_sub_tendstoInMeasure (hCLT.continuous_comp hb) hmeas he,hv⟩

/-- The relative expansion and consistency route to tightness does not
need convexity of the actual feasible set. -/
theorem lattice_mle_limit {p : V} (hp : p 1=0) {s : IIDSample P ν} {ℓ : X→V→ℝ}
    {J : V→L[ℝ]V} (H : Information J) {U : ℕ→Ω→V} {Z : Ω'→V}
    (hCLT : TendstoInDistribution U atTop Z (fun _ ↦ P) Q)
    (hexp : UniformExpansion P (localDomain latticeDomain p) (contrast s ℓ p) J U)
    (hrel : RelativeExpansion P (localDomain latticeDomain p) (contrast s ℓ p) J U H.curvature)
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability s ℓ latticeDomain m)
    (hc : Consistent P m.estimate p) :
    let b := argmax halfspace_closed halfspace_zero H
    TendstoInDistribution (rootNError m.estimate p) atTop (b ∘ Z) (fun _ ↦ P) Q ∧
    TendstoInMeasure P (fun n w ↦ contrast s ℓ p n w (rootNError m.estimate p n w)-
      criterion J (U n w) (b (U n w))) atTop (fun _ ↦ 0) := by
  have hpD : p∈latticeDomain := Or.inl hp
  exact lattice_local_limit hp H hCLT hexp (minimizes_local hm)
    (bounded_of_consistent hpD H (boundedInProbability_of_limit hCLT) hrel m hm hc)
    (fun n ↦ by unfold rootNError; exact ((m.measurable_estimate n).sub_const p).aemeasurable.const_smul (Real.sqrt (n:ℝ)))

/-- A fixed implementation cap excludes the infinite-support truth:
eventually every capped candidate has zero product likelihood. -/
theorem capped_missing_mass (B : ℕ) (truth : ProbabilityMeasure ℕ)
    (hpos : ∀ k : ℕ, 0<(truth:Measure ℕ).real {k})
    (s : IIDSample P (truth:Measure ℕ)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ candidate : ProbabilityMeasure ℕ,
      (candidate:Measure ℕ).real {B+1}=0 →
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) candidate <
        Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) truth := by
  have hocc := Lattice.eventually_occupied s (measurableSet_singleton (B+1)) (hpos (B+1))
  filter_upwards [hocc] with w hw
  filter_upwards [hw] with n hn
  intro candidate hc
  obtain ⟨i,hi,hobs⟩ := hn
  exact Lattice.missing_atom_excluded _ truth candidate
    (by unfold Lattice.massLikelihood; exact Finset.prod_pos fun i _ ↦ hpos _) (B+1)
    ⟨⟨i,Finset.mem_range.mp hi⟩,hobs⟩ hc

theorem cmp_truth_positive (η ν : ℝ) (hν : 0<ν) (k : ℕ) :
    (0:ℝ)<(CMPAtoms.law η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν):Measure ℕ).real {k} := by
  rw [CMPAtoms.law_mass η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν) k]
  unfold CMPAtoms.cellMass
  exact div_pos (Real.exp_pos _) (UnivariateML.CMP.partition_pos (η,ν) (Or.inl hν))

theorem cmb_cap_excluded (B : ℕ) (η ν : ℝ) (hν : 0<ν)
    (s : IIDSample P (CMPAtoms.law η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν):Measure ℕ)) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ N≤B, ∀ u : ℝ,
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)
        ⟨CMBAtoms.lawNat N u ν,inferInstance⟩ <
      Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w) (CMPAtoms.law η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν)) := by
  have h := capped_missing_mass B (CMPAtoms.law η ν (show (η,ν)∈UnivariateML.CMP.domain from Or.inl hν))
    (cmp_truth_positive η ν hν) s
  filter_upwards [h] with w hw
  filter_upwards [hw] with n hn
  intro N hN u
  exact hn _ (CMBAtoms.lawNat_mass_zero (by omega) u ν)

/-- The square-root coordinate of inverse size has an n^(1/4) limit,
rather than the root-N rate of inverse size itself. -/
theorem squared_coordinate_limit {p : V} (hp : p 1=0)
    {m : ℕ→Ω→V} {Z : Ω'→V}
    (h : TendstoInDistribution (rootNError m p) atTop Z (fun _ ↦ P) Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ Real.sqrt (Real.sqrt (n:ℝ))*Real.sqrt (m n w 1))
      atTop (fun w ↦ Real.sqrt (Z w 1)) (fun _ ↦ P) Q := by
  have hc : Continuous (fun z : V ↦ Real.sqrt (z 1)) :=
    Real.continuous_sqrt.comp (PiLp.continuous_apply 2 _ 1)
  have h' := h.continuous_comp hc
  apply h'.congr
  · intro n
    exact ae_of_all _ fun w ↦ by
      change Real.sqrt ((rootNError m p n w) 1)=_
      unfold rootNError
      rw [PiLp.smul_apply,PiLp.sub_apply,hp,sub_zero,smul_eq_mul,Real.sqrt_mul (Real.sqrt_nonneg _)]
  · exact ae_of_all _ fun _ ↦ rfl

/- Product likelihoods with missing support points: smooth the candidate
toward the full-support truth, but only as an exclusion device. -/
section Product
variable {Θ : Type*} [MeasurableSpace Θ]
def productLikelihood (s : IIDSample P ν) (mass : X→Θ→ℝ) (n : ℕ) (w : Ω) (p : Θ) : ℝ :=
  ∏ i∈Finset.range n,mass (s.obs i w) p

def ProductMaximizes (s : IIDSample P ν) (mass : X→Θ→ℝ) (D : Set Θ) (m : EstimatorSequence Ω Θ) : Prop :=
  Tendsto (fun n ↦ P {w | ¬(m.estimate n w∈D ∧
    IsMaxOn (productLikelihood s mass n w) D (m.estimate n w))}) atTop (𝓝 0)
end Product

def positiveMassDomain : Set (ℕ→ℝ) := {w | (∀ k,0<w k) ∧ HasSum w 1}
def massLog (k : ℕ) (w : ℕ→ℝ) : ℝ := Real.log (w k)

theorem positiveMass_exp {w : ℕ→ℝ} (hw : w∈positiveMassDomain) (k : ℕ) :
    Real.exp (massLog k w)=w k := Real.exp_log (hw.1 k)

theorem separated_product_excluded {μ : Measure ℕ} [IsProbabilityMeasure μ]
    {w : ℕ→ℝ} (hw : w∈positiveMassDomain)
    (hμ : ∀ k,μ.real {k}=w k) (hi : Integrable (fun k ↦ Real.log (w k)) μ)
    (s : IIDSample P μ) (j : ℕ) {ε : ℝ} (hε : 0<ε) :
    ∃ E : ℕ→Set Ω, Tendsto (fun n ↦ P (E n)ᶜ) atTop (𝓝 0) ∧
      ∀ n om, om∈E n → ∀ v : ℕ→ℝ, (∀ k,0≤v k) → HasSum v 1 →
      ε≤|v j-w j| →
        (∏ i∈Finset.range n,v (s.obs i om)) < ∏ i∈Finset.range n,w (s.obs i om) := by
  obtain ⟨δ,hδ,E,hE,hgood⟩ := DiscreteCommon.excludes_mass
    (truth:=w) (domain:=positiveMassDomain) (L:=massLog) s
    (fun p hp ↦ by
      have he : DiscreteCommon.mass massLog p=p := funext (positiveMass_exp hp)
      rw [he]
      exact hp.2)
    hw hi (by
      simp only [DiscreteCommon.mass,positiveMass_exp hw]
      exact DiscreteCommon.hasSum_integral_mass w hμ hi)
    (fun k ↦ by rw [DiscreteCommon.frequency_integral_mass w hμ,DiscreteCommon.mass,positiveMass_exp hw])
    j (half_pos hε)
  let a := min (1/2:ℝ) (1-Real.exp (-δ/2))
  have ha : 0<a := lt_min (by norm_num) (sub_pos.mpr (Real.exp_lt_one_iff.mpr (by linarith)))
  have ha1 : a≤1/2 := min_le_left _ _
  have ha' : 0<1-a := by linarith
  have hlog : -δ<Real.log (1-a) := by
    have h := Real.log_le_log (Real.exp_pos (-δ/2)) (show Real.exp (-δ/2)≤1-a by
      dsimp [a]; linarith [min_le_right (1/2:ℝ) (1-Real.exp (-δ/2))])
    rw [Real.log_exp] at h
    linarith
  refine ⟨E,hE,?_⟩
  intro n om hom v hv hsum hsep
  let z (k : ℕ) := (1-a)*v k+a*w k
  have hz : z∈positiveMassDomain := ⟨fun k ↦ add_pos_of_nonneg_of_pos
    (mul_nonneg ha'.le (hv k)) (mul_pos ha (hw.1 k)),by
      have h := (hsum.mul_left (1-a)).add (hw.2.mul_left a)
      simpa only [mul_one,sub_add_cancel] using h⟩
  have hsep' : ε/2≤|z j-w j| := by
    have he : z j-w j=(1-a)*(v j-w j) := by dsimp [z]; ring
    rw [he,abs_mul,abs_of_pos ha']
    calc
      _ ≤ (1/2:ℝ)*|v j-w j| := by linarith
      _ ≤ _ := mul_le_mul_of_nonneg_right (by linarith) (abs_nonneg _)
  have hh := hgood n om hom z ⟨hz,by simpa only [DiscreteCommon.mass,positiveMass_exp hz,positiveMass_exp hw] using hsep'⟩
  by_contra! hmax
  have htrue : 0<∏ i∈Finset.range n,w (s.obs i om) := Finset.prod_pos fun _ _ ↦ hw.1 _
  have hfit : 0<∏ i∈Finset.range n,v (s.obs i om) := htrue.trans_le hmax
  have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<v (s.obs i om) := by
    by_contra! hh
    have h0 := le_antisymm hh (hv _)
    exact hfit.ne' (Finset.prod_eq_zero hi h0)
  have hcmp := Real.log_le_log htrue hmax
  rw [Real.log_prod (fun _ _ ↦ (hw.1 _).ne'),Real.log_prod (fun i hi ↦ (hpos i hi).ne')] at hcmp
  have hbound (i : ℕ) (hi : i∈Finset.range n) :
      Real.log (v (s.obs i om))+Real.log (1-a)≤massLog (s.obs i om) z := by
    rw [add_comm,← Real.log_mul ha'.ne' (hpos i hi).ne']
    exact Real.log_le_log (mul_pos ha' (hpos i hi)) (le_add_of_nonneg_right (mul_nonneg ha.le (hw.1 _).le))
  have hsum' := Finset.sum_le_sum (s:=Finset.range n) hbound
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hsum'
  simp only [massLog] at hsum'
  have hn : 0<n := by
    by_contra! hn
    have hn0 : n=0 := by omega
    subst n
    simp [DiscreteCommon.mass,meanGap,empiricalMean] at hh
    linarith
  have hn' : 0<(n:ℝ) := by exact_mod_cast hn
  have hmean : δ < empiricalMean s (fun k ↦ massLog k w) n om-
      empiricalMean s (fun k ↦ massLog k z) n om := hh
  unfold empiricalMean at hmean
  simp only [smul_eq_mul,massLog] at hmean
  have hbad := (mul_lt_mul_of_pos_left hmean hn')
  rw [mul_sub,← mul_assoc,← mul_assoc,mul_inv_cancel₀ hn'.ne',one_mul,one_mul] at hbad
  nlinarith only [hbad,hcmp,hsum',mul_lt_mul_of_pos_left hlog hn']

theorem product_consistent_of_mass_recovery {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [MeasurableSpace E] [BorelSpace E]
    {μ : Measure ℕ} [IsProbabilityMeasure μ] {mass : ℕ→E→ℝ} {D : Set E} {p : E}
    (hp : p∈D) (hpos : ∀ k,0<mass k p)
    (hμ : ∀ k,μ.real {k}=mass k p)
    (hi : Integrable (fun k ↦ Real.log (mass k p)) μ)
    (hnorm : ∀ z∈D, (∀ k,0≤mass k z) ∧ HasSum (fun k ↦ mass k z) 1)
    (F : Finset ℕ)
    (hsep : ∀ ε>0, ∃ δ>0, ∀ z∈D, ε≤dist z p → ∃ j∈F, δ≤|mass j z-mass j p|)
    (s : IIDSample P μ) (m : EstimatorSequence Ω E) (hm : ProductMaximizes s mass D m) :
    Consistent P m.estimate p := by
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ,hδ,hsep'⟩ := hsep ε hε
  let w : ℕ→ℝ := fun k ↦ mass k p
  have hw : w∈positiveMassDomain := ⟨hpos,(hnorm p hp).2⟩
  let C (n : ℕ) (om : Ω) (z : E) : ℝ :=
    if productLikelihood s mass n om z<productLikelihood s mass n om p then 1 else 0
  let S (j : ℕ) := {z∈D | δ≤|mass j z-mass j p|}
  have hE (j : ℕ) (hj : j∈F) : ∃ d>0, Excludes P C (S j) d := by
    obtain ⟨G,hG,hGgood⟩ := separated_product_excluded hw hμ hi s j hδ
    refine ⟨1/2,by norm_num,G,hG,?_⟩
    intro n om hom z hz
    have he := hGgood n om hom (fun k ↦ mass k z) (hnorm z hz.1).1 (hnorm z hz.1).2 hz.2
    change productLikelihood s mass n om z<productLikelihood s mass n om p at he
    norm_num [C,he]
  obtain ⟨d,hd,G,hG,hgood⟩ := excludes_finite (P:=P) F S hE
  unfold ProductMaximizes at hm
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (tendsto_const_nhds (x:=(0:ℝ≥0∞)))
    (by simpa only [add_zero] using hm.add hG) (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ (measure_mono (t:=
    {om | ¬(m.estimate n om∈D ∧ IsMaxOn (productLikelihood s mass n om) D (m.estimate n om))} ∪
    (G n)ᶜ) ?_).trans (measure_union_le _ _)
  intro om hom
  by_contra! h
  have hmax : m.estimate n om∈D ∧ IsMaxOn (productLikelihood s mass n om) D (m.estimate n om) := by
    by_contra! hh
    exact h (Or.inl hh)
  have hg : om∈G n := by by_contra hh; exact h (Or.inr hh)
  obtain ⟨j,hj,hj'⟩ := hsep' (m.estimate n om) hmax.1 hom
  have hbad := hgood n om hg (m.estimate n om) (mem_iUnion.mpr ⟨j,mem_iUnion.mpr ⟨hj,⟨hmax.1,hj'⟩⟩⟩)
  have hle := hmax.2 hp
  change productLikelihood s mass n om p≤productLikelihood s mass n om (m.estimate n om) at hle
  simp [C,not_lt.mpr hle] at hbad
  linarith

end
end Asymptotics.DiscreteGrowingSizeFace
end
