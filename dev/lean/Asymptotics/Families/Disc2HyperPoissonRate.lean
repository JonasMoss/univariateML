module

public import Asymptotics.Families.Disc2HyperPoissonBounds
import all Asymptotics.Families.Disc2HyperPoissonModel
import all Asymptotics.Families.Disc2HyperPoissonBounds
import all Asymptotics.Face.NBinomUnconditional
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.Disc2HyperPoissonRate
open Face
open Disc2HyperPoissonModel (Label Represents good model)
open Disc2BNBinomPoissonFit (productCoeff product_moments)
open Face.NBinom (jointQuadratic information score truth hessianError)
local notation "V" => EuclideanSpace ℝ (Fin 2)

noncomputable def effective (μ : ℝ) (z : Label) : V :=
  WithLp.toLp 2 ![z.1-μ^2*(z.2.1+z.2.2),-(z.2.1+z.2.2)]

noncomputable def X (μ : ℝ) (z : Label) (n : ℕ) : V :=
  scale n • (effective μ z-truth μ)

noncomputable def coeff (μ : ℝ) (k : ℕ) := ((k:ℝ)-μ)/μ

noncomputable def alpha (μ : ℝ) := 1+μ^2
noncomputable def radius (μ : ℝ) := min 1 (μ/2)/(2*alpha μ)

noncomputable def env (μ D : ℝ) (k : ℕ) :=
  (Disc2HyperPoissonBounds.env (μ+1) D k+Disc2HyperPoissonPoly.env μ k)*(alpha μ)^3

theorem env_integrable (μ D : ℝ) : Integrable (env μ D) (poissonMeasure μ.toNNReal) :=
  ((Disc2HyperPoissonBounds.env_integrable μ (μ+1) D).add
    (Disc2HyperPoissonPoly.env_integrable μ)).mul_const _

theorem coeff_moments {μ : ℝ} (hμ : 0<μ) :
    Integrable (coeff μ) (poissonMeasure μ.toNNReal) ∧
    (∫ k,coeff μ k ∂poissonMeasure μ.toNNReal)=0 := by
  have he : coeff μ=fun k : ℕ ↦ 0*(k:ℝ)^4+0*(k:ℝ)^3+0*(k:ℝ)^2+μ⁻¹*k-1 := by
    ext k; unfold coeff; field_simp [hμ.ne']; ring
  have he' : coeff μ=fun k : ℕ ↦ 0*(k:ℝ)^4+0*(k:ℝ)^3+0*(k:ℝ)^2+μ⁻¹*k+(-1) := by rw [he]; ext; ring
  rw [he']
  refine ⟨Face.NBinom.poly_integrable _ _ _ _ _ _,?_⟩
  rw [Face.NBinom.poly_integral,Real.coe_toNNReal _ hμ.le]
  field_simp <;> ring

theorem alpha_pos (μ : ℝ) : 0<alpha μ := by unfold alpha; nlinarith [sq_nonneg μ]
theorem radius_pos {μ : ℝ} (hμ : 0<μ) : 0<radius μ := div_pos (lt_min one_pos (half_pos hμ)) (by positivity [alpha_pos μ])

theorem coordinate_bounds (μ : ℝ) {z : Label} {Q : ProbabilityMeasure ℕ}
    (hz : Represents z Q) (hg : good Q) :
    let R := ‖effective μ z-truth μ‖
    let c := z.2.1+z.2.2
    |z.1-μ|≤alpha μ*R ∧ 0≤c ∧ c≤R ∧ 0≤z.2.1*z.2.2 ∧ z.2.1*z.2.2≤R^2 := by
  intro R c
  have H := Disc2HyperPoissonModel.good_chart hz hg
  have hc0 : 0≤c := add_nonneg H.2.1.1 H.2.2.1.1
  have hc : c≤R := by
    have h := PiLp.norm_apply_le (effective μ z-truth μ) 1
    change |-c-0|≤R at h
    rwa [sub_zero,abs_neg,abs_of_nonneg hc0] at h
  have hd := PiLp.norm_apply_le (effective μ z-truth μ) 0
  change |z.1-μ^2*c-μ|≤R at hd
  have hδ : |z.1-μ|≤alpha μ*R := by
    rw [show z.1-μ=(z.1-μ^2*c-μ)+μ^2*c by ring]
    refine (abs_add_le _ _).trans ?_
    rw [abs_of_nonneg (mul_nonneg (sq_nonneg _) hc0)]
    unfold alpha
    nlinarith [mul_le_mul_of_nonneg_left hc (sq_nonneg μ)]
  have hw0 := mul_nonneg H.2.1.1 H.2.2.1.1
  have hw : z.2.1*z.2.2≤c^2 := by unfold c; nlinarith [sq_nonneg z.2.1,sq_nonneg z.2.2]
  exact ⟨hδ,hc0,hc,hw0,hw.trans (pow_le_pow_left₀ hc0 hc 2)⟩

/-- Signed cell expansion with centered quadratic correction terms, both
one-sided on support and two-sided on the growing observation collar. -/
theorem cell_bounds {μ : ℝ} (hμ : 0<μ) :
    ∃ D≥0,∀ z Q,Represents z Q → good Q → ‖effective μ z-truth μ‖≤radius μ →
      ∀ k : ℕ,0<(Q:Measure ℕ).real {k} →
      let R := ‖effective μ z-truth μ‖
      let c := z.2.1+z.2.2
      let δ := z.1-μ
      let e := log ((Q:Measure ℕ).real {k})-Face.NBinom.logDensity k (truth μ)-
        jointQuadratic k μ (δ-μ^2*c) (-c)-
        (-2*μ*δ*c+μ^3*c^2)*coeff μ k-(z.2.1*z.2.2)*productCoeff μ k
      e≤R^3*env μ D k ∧ ((k:ℝ)*c≤1/4 → |e|≤R^3*env μ D k) := by
  obtain ⟨D,hD,H⟩ := Disc2HyperPoissonBounds.represented_bounds (show 0<μ+1 by positivity)
  refine ⟨D,hD,?_⟩
  intro z Q hz hg hs k hk R c δ e
  obtain ⟨hd,hc0,hc,hw0,hw⟩ := coordinate_bounds μ hz hg
  change |δ|≤alpha μ*R at hd
  change c≤R at hc
  have hR : 0≤R := norm_nonneg _
  have hα : 1≤alpha μ := by unfold alpha; nlinarith [sq_nonneg μ]
  have hsmall : alpha μ*R≤min 1 (μ/2)/2 := by
    have H := (le_div_iff₀ (show 0<2*alpha μ by positivity [alpha_pos μ])).mp hs
    linarith
  have hR' : R≤alpha μ*R := by nlinarith [mul_nonneg hR (sub_nonneg.mpr hα)]
  have hc' : c≤1/2 := by linarith [min_le_left 1 (μ/2)]
  have hM : z.1≤μ+1 := by linarith [(abs_le.mp hd).2,min_le_left 1 (μ/2)]
  have hc2 : |(-c)|≤alpha μ*R := by rw [abs_neg,abs_of_nonneg hc0]; exact hc.trans hR'
  have hw' : z.2.1*z.2.2≤(alpha μ*R)^2 := hw.trans (pow_le_pow_left₀ hR hR' 2)
  have P := Disc2HyperPoissonPoly.polynomial_remainder hμ (mul_nonneg (alpha_pos μ).le hR)
    (by linarith [min_le_left 1 (μ/2)]) (by linarith [min_le_right 1 (μ/2)])
    hd hc2 hw0 hw' k
  have C := H z Q hz hg hM hc' k hk
  let A := log ((Q:Measure ℕ).real {k})-Disc2BNBinomPoissonZero.cellPoly z.1 (-c) (z.2.1*z.2.2) k
  let B := Disc2BNBinomPoissonZero.cellPoly z.1 (-c) (z.2.1*z.2.2) k-Face.NBinom.logDensity k (truth μ)-
    jointQuadratic k μ (δ-μ^2*c) (-c)-(-2*μ*δ*c+μ^3*c^2)*coeff μ k-(z.2.1*z.2.2)*productCoeff μ k
  have he : e=A+B := by unfold e A B; ring
  have hB : |B|≤(alpha μ*R)^3*Disc2HyperPoissonPoly.env μ k := by
    have hd' : μ+δ=z.1 := by unfold δ; ring
    rw [hd'] at P
    convert P using 2 <;> unfold B coeff <;> ring
  have henv : 0≤Disc2HyperPoissonBounds.env (μ+1) D k := by unfold Disc2HyperPoissonBounds.env; positivity
  have hmul : Disc2HyperPoissonBounds.env (μ+1) D k*c^3≤
      Disc2HyperPoissonBounds.env (μ+1) D k*(alpha μ*R)^3 :=
    mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hc0 (hc.trans hR') 3) henv
  rw [he]
  refine ⟨?_,fun hcollar ↦ ?_⟩
  · have C1 : A≤Disc2HyperPoissonBounds.env (μ+1) D k*c^3 := C.1
    have H' := C1.trans hmul
    unfold env
    linarith only [H', (le_abs_self B).trans hB]
  · have H' := (C.2 hcollar).trans hmul
    have H'' := (abs_add_le A B).trans (add_le_add H' hB)
    unfold env
    convert H'' using 1 <;> ring


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def loss {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal))
    (n : ℕ) (ω : Ω) (Q : ProbabilityMeasure ℕ) :=
  ∑ i∈Finset.range n,(Face.NBinom.logDensity (s.obs i ω) (truth μ)-log ((Q:Measure ℕ).real {s.obs i ω}))

noncomputable def coeffBound (μ : ℝ) := 2*μ*alpha μ+μ^3

noncomputable def error {μ : ℝ} (D : ℝ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (n : ℕ) (ω : Ω) (R : ℝ) :=
  hessianError s n ω+coeffBound μ*|empiricalMean s (coeff μ) n ω|+
    |empiricalMean s (productCoeff μ) n ω|+R*empiricalMean s (env μ D) n ω

theorem sample_bounds {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {D : ℝ} (hD : 0≤D)
    (hcell : ∀ z Q,Represents z Q → good Q → ‖effective μ z-truth μ‖≤radius μ →
      ∀ k : ℕ,0<(Q:Measure ℕ).real {k} →
      let R := ‖effective μ z-truth μ‖
      let c := z.2.1+z.2.2
      let δ := z.1-μ
      let e := log ((Q:Measure ℕ).real {k})-Face.NBinom.logDensity k (truth μ)-
        jointQuadratic k μ (δ-μ^2*c) (-c)-
        (-2*μ*δ*c+μ^3*c^2)*coeff μ k-(z.2.1*z.2.2)*productCoeff μ k
      e≤R^3*env μ D k ∧ ((k:ℝ)*c≤1/4 → |e|≤R^3*env μ D k))
    {n : ℕ} (hn : 0<n) (ω : Ω) {z : Label} {Q : ProbabilityMeasure ℕ} (hz : Represents z Q) (hg : good Q)
    (hs : ‖effective μ z-truth μ‖≤radius μ)
    (hpos : ∀ i∈Finset.range n,0<(Q:Measure ℕ).real {s.obs i ω}) :
    let R := ‖effective μ z-truth μ‖
    let h := X μ z n
    let q := criterion (information μ) (normalizedScore s (score μ) n ω) h
    let E := error D s n ω R
    q-loss s n ω Q≤‖h‖^2*E ∧
      ((∀ i∈Finset.range n,(s.obs i ω:ℝ)*(z.2.1+z.2.2)≤1/4) →
      |loss s n ω Q-q|≤‖h‖^2*E) := by
  intro R h q E
  let c := z.2.1+z.2.2
  let δ := z.1-μ
  let τ := -c
  let d := δ-μ^2*c
  let a := -2*μ*δ*c+μ^3*c^2
  let b := z.2.1*z.2.2
  let S := scale n
  have hS : 0<S := scale_pos n
  have hS2 : S^2=(n:ℝ) := by unfold S; rw [scale_eq hn,sq_sqrt (by positivity)]
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hnorm : ‖h‖=S*R := by unfold h X R S; rw [norm_smul,Real.norm_of_nonneg hS.le]
  have hnorm2 : ‖h‖^2=(n:ℝ)*R^2 := by rw [hnorm,mul_pow,hS2]
  obtain ⟨hδ,hc0,hc,hb0,hb⟩ := coordinate_bounds μ hz hg
  change |δ|≤alpha μ*R at hδ
  change 0≤c at hc0
  change c≤R at hc
  change 0≤b at hb0
  change b≤R^2 at hb
  have ha : |a|≤coeffBound μ*R^2 := by
    unfold a coeffBound
    calc
      _≤|-2*μ*δ*c|+|μ^3*c^2| := abs_add_le _ _
      _≤2*μ*(alpha μ*R)*R+μ^3*R^2 := by
        simp only [abs_mul,abs_neg,abs_of_nonneg (by norm_num : (0:ℝ)≤2),abs_of_pos hμ,abs_of_nonneg hc0,abs_pow]
        gcongr <;> positivity [alpha_pos μ,norm_nonneg (effective μ z-truth μ)]
      _=_ := by ring
  have hd : d=S⁻¹*h 0 := by
    unfold h X effective truth d δ c S
    change _ = (scale n)⁻¹*(scale n*(z.1-μ^2*(z.2.1+z.2.2)-μ))
    field_simp [(scale_pos n).ne'] <;> ring
  have ht : τ=S⁻¹*h 1 := by
    unfold h X effective truth τ c S
    change _ = (scale n)⁻¹*(scale n*(-(z.2.1+z.2.2)-0))
    field_simp [(scale_pos n).ne'] <;> ring
  let L := -loss s n ω Q
  let T := ∑ i∈Finset.range n,jointQuadratic (s.obs i ω) μ d τ
  let F := empiricalMean s (coeff μ) n ω
  let G := empiricalMean s (productCoeff μ) n ω
  let B := empiricalMean s (env μ D) n ω
  have hrem (i : ℕ) (hi : i∈Finset.range n) := hcell z Q hz hg hs (s.obs i ω) (hpos i hi)
  have hid : L-T-(n:ℝ)*a*F-(n:ℝ)*b*G =
      ∑ i∈Finset.range n,(log ((Q:Measure ℕ).real {s.obs i ω})-
        Face.NBinom.logDensity (s.obs i ω) (truth μ)-
        jointQuadratic (s.obs i ω) μ d τ-a*coeff μ (s.obs i ω)-b*productCoeff μ (s.obs i ω)) := by
    unfold L loss T F G empiricalMean
    simp only [smul_eq_mul,Finset.sum_sub_distrib,← Finset.mul_sum]
    field_simp [hnR.ne']; ring
  have hE : R^3*(∑ i∈Finset.range n,env μ D (s.obs i ω))=(n:ℝ)*R^3*B := by
    unfold B empiricalMean
    rw [smul_eq_mul]
    field_simp [hnR.ne']
  have hL : L-T-(n:ℝ)*a*F-(n:ℝ)*b*G≤(n:ℝ)*R^3*B := by
    rw [hid,← hE,Finset.mul_sum]
    exact Finset.sum_le_sum (fun i hi ↦ (hrem i hi).1)
  have hL' (hcollar : ∀ i∈Finset.range n,(s.obs i ω:ℝ)*c≤1/4) :
      |L-T-(n:ℝ)*a*F-(n:ℝ)*b*G|≤(n:ℝ)*R^3*B := by
    rw [hid,← hE,Finset.mul_sum]
    exact (Finset.abs_sum_le_sum_abs _ _).trans (Finset.sum_le_sum (fun i hi ↦ (hrem i hi).2 (hcollar i hi)))
  have heA : |(n:ℝ)*a*F+(n:ℝ)*b*G|≤(n:ℝ)*R^2*(coeffBound μ*|F|+|G|) := by
    refine (abs_add_le _ _).trans ?_
    simp only [abs_mul,abs_of_pos hnR,abs_of_nonneg hb0]
    have H₁ := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left ha hnR.le) (abs_nonneg F)
    have H₂ := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hb hnR.le) (abs_nonneg G)
    linarith only [H₁,H₂]
  have hin (k : ℕ) : jointQuadratic k μ d τ =
      S⁻¹*⟪score μ k,h⟫ + d^2*Face.NBinom.meanQuadratic μ k+d*τ*Face.NBinom.crossQuadratic μ k+
        τ^2*Face.NBinom.tauQuadratic μ k := by
    rw [PiLp.inner_apply,Fin.sum_univ_two]
    simp only [RCLike.inner_apply,conj_trivial]
    simp only [score,WithLp.ofLp_toLp,Matrix.cons_val_zero,Matrix.cons_val_one]
    unfold jointQuadratic Face.NBinom.meanQuadratic Face.NBinom.crossQuadratic Face.NBinom.tauQuadratic
    rw [hd,ht]; ring
  have hquad : T = ⟪normalizedScore s (score μ) n ω,h⟫+
      (h 0)^2*empiricalMean s (Face.NBinom.meanQuadratic μ) n ω+
      h 0*h 1*empiricalMean s (Face.NBinom.crossQuadratic μ) n ω+
      (h 1)^2*empiricalMean s (Face.NBinom.tauQuadratic μ) n ω := by
    unfold T
    simp_rw [hin,Finset.sum_add_distrib,← Finset.mul_sum,normalizedScore,real_inner_smul_left,sum_inner,
      empiricalMean,smul_eq_mul,← scale_eq hn]
    rw [hd,ht,show scale n=S from rfl]
    field_simp [hS.ne',hnR.ne']
    rw [← hS2]
    field_simp [hS.ne'] <;> ring
  let a₀ := empiricalMean s (Face.NBinom.meanQuadratic μ) n ω + μ⁻¹/2
  let a₁ := empiricalMean s (Face.NBinom.crossQuadratic μ) n ω
  let a₂ := empiricalMean s (Face.NBinom.tauQuadratic μ) n ω + μ^2/4
  have hdiff : T+q=(h 0)^2*a₀+h 0*h 1*a₁+(h 1)^2*a₂ := by
    unfold q
    rw [hquad,criterion,Face.NBinom.information_inner]
    unfold a₀ a₁ a₂
    ring
  have hqb : |T+q|≤‖h‖^2*hessianError s n ω := by
    rw [hdiff]
    change _≤_*(|a₀|+|a₁|+|a₂|)
    calc
      _≤|(h 0)^2*a₀|+|h 0*h 1*a₁|+|(h 1)^2*a₂| :=
        (abs_add_le _ _).trans (add_le_add_left (abs_add_le _ _) _)
      _≤‖h‖^2*|a₀|+‖h‖^2*|a₁|+‖h‖^2*|a₂| := by
        simp only [abs_mul,abs_pow,pow_two]
        gcongr <;> exact PiLp.norm_apply_le h _
      _=_ := by ring
  have hE' : ‖h‖^2*E=‖h‖^2*hessianError s n ω+
      (n:ℝ)*R^2*(coeffBound μ*|F|+|G|)+(n:ℝ)*R^3*B := by
    rw [hnorm2]
    unfold E error F G B
    ring
  rw [hE']
  constructor
  · change q+L≤_
    linarith only [hL,(le_abs_self _).trans heA,(le_abs_self _).trans hqb]
  · intro hcollar
    rw [show loss s n ω Q= -L by simp [L]]
    rw [show -L-q= -((L-T-(n:ℝ)*a*F-(n:ℝ)*b*G)+((n:ℝ)*a*F+(n:ℝ)*b*G)+(T+q)) by ring,abs_neg]
    have H := (abs_add_le ((L-T-(n:ℝ)*a*F-(n:ℝ)*b*G)+((n:ℝ)*a*F+(n:ℝ)*b*G)) (T+q)).trans
      (add_le_add (abs_add_le _ _) le_rfl)
    linarith only [H,hL' hcollar,heA,hqb]



/-- Uniform one-sided likelihood control, with the opposite bound on the
count collar. The event depends only on empirical polynomial moments. -/
theorem relative_event {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {ε : ℝ} (hε : 0<ε) :
    ∃ r>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,0<n → ω∈G n → ∀ z Q,Represents z Q → good Q → ‖effective μ z-truth μ‖≤r →
        (∀ i∈Finset.range n,0<(Q:Measure ℕ).real {s.obs i ω}) →
        let h := X μ z n
        let q := criterion (information μ) (normalizedScore s (score μ) n ω) h
        q-loss s n ω Q≤ε*‖h‖^2 ∧
        ((∀ i∈Finset.range n,(s.obs i ω:ℝ)*(z.2.1+z.2.2)≤1/4) →
          |loss s n ω Q-q|≤ε*‖h‖^2) := by
  obtain ⟨D,hD,H⟩ := cell_bounds hμ
  let F := empiricalMean s (coeff μ)
  let C := empiricalMean s (productCoeff μ)
  let E := empiricalMean s (env μ D)
  let A := hessianError s
  let m := ∫ k,env μ D k ∂poissonMeasure μ.toNNReal
  let B := |m|+1
  let K := coeffBound μ+1
  have hB : 0<B := by unfold B; positivity
  have hK : 0<K := by unfold K coeffBound alpha; positivity
  have hF : TendstoInMeasure P F atTop (fun _ ↦ 0) := by
    have hh := s.empiricalMean_tendsto_ae Measurable.of_discrete (coeff_moments hμ).1
    rw [(coeff_moments hμ).2] at hh
    exact tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable) hh
  have hC : TendstoInMeasure P C atTop (fun _ ↦ 0) := by
    have hh := s.empiricalMean_tendsto_ae Measurable.of_discrete (product_moments hμ).1
    rw [(product_moments hμ).2] at hh
    exact tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable) hh
  have hE : TendstoInMeasure P E atTop (fun _ ↦ m) :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s _ n).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae Measurable.of_discrete (env_integrable μ D))
  have hA := Face.NBinom.hessian_error_lln hμ s
  have hF' := tendstoInMeasure_iff_norm.mp hF (ε/(4*K)) (by positivity)
  have hC' := tendstoInMeasure_iff_norm.mp hC (ε/4) (by positivity)
  have hA' := tendstoInMeasure_iff_norm.mp hA (ε/4) (by positivity)
  have hE' := tendstoInMeasure_iff_norm.mp hE 1 one_pos
  let A' (n : ℕ) := {ω | ε/4≤‖A n ω-0‖}
  let F' (n : ℕ) := {ω | ε/(4*K)≤‖F n ω-0‖}
  let C' (n : ℕ) := {ω | ε/4≤‖C n ω-0‖}
  let E' (n : ℕ) := {ω | 1≤‖E n ω-m‖}
  let G n := ((A' n∪F' n)∪(C' n∪E' n))ᶜ
  let r := min (radius μ) (ε/(4*B))
  refine ⟨r,lt_min (radius_pos hμ) (by positivity),G,?_,?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa only [add_zero] using (hA'.add hF').add (hC'.add hE'))
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
    unfold G
    rw [compl_compl]
    exact (measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _))
  intro n ω hn hw z Q hz hg hr hpos
  have H' := sample_bounds hμ s hD H hn ω hz hg (hr.trans (min_le_left _ _)) hpos
  have hw' : ω∉(A' n∪F' n)∪(C' n∪E' n) := hw
  simp only [mem_union,not_or,A',F',C',E',mem_setOf_eq,sub_zero,Real.norm_eq_abs,not_le] at hw'
  have hA0 : A n ω<ε/4 := (le_abs_self _).trans_lt hw'.1.1
  have hF0 : |F n ω|<ε/(4*K) := hw'.1.2
  have hC0 : |C n ω|<ε/4 := hw'.2.1
  have hE0 : E n ω≤B := by unfold B; linarith [(abs_lt.mp hw'.2.2).2,le_abs_self m]
  have hR := hr.trans (min_le_right _ _)
  have hcB : 0≤coeffBound μ := by unfold coeffBound alpha; positivity
  have hF1 : coeffBound μ*|F n ω|≤ε/4 := by
    have H := (lt_div_iff₀ (show 0<4*K by positivity)).mp hF0
    unfold K at H
    nlinarith [abs_nonneg (F n ω)]
  have hE1 : ‖effective μ z-truth μ‖*E n ω≤ε/4 := by
    have H := mul_le_mul_of_nonneg_left hE0 (norm_nonneg (effective μ z-truth μ))
    have H' := (le_div_iff₀ (show 0<4*B by positivity)).mp hR
    linarith
  have herr : error D s n ω ‖effective μ z-truth μ‖≤ε := by
    change A n ω+coeffBound μ*|F n ω|+|C n ω|+‖effective μ z-truth μ‖*E n ω≤ε
    linarith only [hA0,hF1,hC0,hE1]
  have H'' := mul_le_mul_of_nonneg_left herr (sq_nonneg ‖X μ z n‖)
  exact ⟨H'.1.trans (by simpa [mul_comm] using H''),fun hc ↦ (H'.2 hc).trans (by simpa [mul_comm] using H'')⟩



theorem effective_consistent {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    Consistent P (fun n w ↦ effective μ (z n w)) (truth μ) := by
  have H := Disc2HyperPoissonModel.consistent (show 0<μ.toNNReal by positivity) s fit z hz hfit
  rw [Real.coe_toNNReal _ hμ.le] at H
  let f (x : ℝ×ℝ) : V := WithLp.toLp 2 ![x.1-μ^2*x.2,-x.2]
  have hc : Continuous f := by
    unfold f
    apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    apply continuous_pi
    intro i; fin_cases i <;> simp <;> fun_prop
  have := PoissonCornerCellConsistency.continuous_consistent hc.continuousAt H
  have he : f (μ,0)=truth μ := by
    unfold f truth
    simp
  rw [he] at this
  exact this

theorem truth_log {μ : ℝ} (hμ : 0<μ) (k : ℕ) :
    Face.NBinom.logDensity k (truth μ)=log ((poissonMeasure μ.toNNReal).real {k}) := by
  unfold Face.NBinom.logDensity truth
  rw [poissonMeasure_real_singleton,Real.coe_toNNReal _ hμ.le]
  simp only [Matrix.cons_val_zero,Matrix.cons_val_one,ite_true]
  rw [log_div (by positivity) (by positivity),log_mul (by positivity) (by positivity),log_pow,log_exp]
  ring

theorem max_positive {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q) :
    ∀ i∈Finset.range n,0<(Q:Measure ℕ).real {s.obs i ω} := by
  let T := Disc2HyperPoissonModel.truth μ.toNNReal
  have hT : T∈model := by
    exact ⟨((μ.toNNReal:ℝ),0,0),Or.inl ⟨μ.toNNReal,rfl,rfl⟩⟩
  have H := hmax hT
  change (∏ i : Fin n,(T:Measure ℕ).real {s.obs i ω})≤∏ i : Fin n,(Q:Measure ℕ).real {s.obs i ω} at H
  have hTpos (i : Fin n) : 0<(T:Measure ℕ).real {s.obs i ω} := by
    change 0<(poissonMeasure μ.toNNReal).real {s.obs i ω}
    rw [poissonMeasure_real_singleton]
    positivity
  have H' := (Finset.prod_pos (fun i (_:i∈(Finset.univ:Finset (Fin n))) ↦ hTpos i)).trans_le H
  intro i hi
  by_contra! hh
  let j : Fin n := ⟨i,Finset.mem_range.mp hi⟩
  have he : (Q:Measure ℕ).real {s.obs j ω}=0 := le_antisymm hh measureReal_nonneg
  rw [Finset.prod_eq_zero (Finset.mem_univ j) he] at H'
  exact (lt_irrefl _ H')

theorem loss_max {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q T : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q)
    (hT : T∈model) (hpos : ∀ i∈Finset.range n,0<(T:Measure ℕ).real {s.obs i ω}) :
    loss s n ω Q≤loss s n ω T := by
  have H := hmax hT
  change (∏ i : Fin n,(T:Measure ℕ).real {s.obs i ω})≤∏ i : Fin n,(Q:Measure ℕ).real {s.obs i ω} at H
  rw [Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (T:Measure ℕ).real {s.obs i ω}),
      Fin.prod_univ_eq_prod_range (fun i : ℕ ↦ (Q:Measure ℕ).real {s.obs i ω})] at H
  have hlog := Real.log_le_log (Finset.prod_pos hpos) H
  rw [Real.log_prod (fun i hi ↦ (hpos i hi).ne'),
      Real.log_prod (fun i hi ↦ (max_positive hμ s hmax i hi).ne')] at hlog
  unfold loss
  simp only [Finset.sum_sub_distrib]
  linarith

theorem loss_nonpos {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    {n : ℕ} {ω : Ω} {Q : ProbabilityMeasure ℕ}
    (hmax : IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i ω)) model Q) :
    loss s n ω Q≤0 := by
  let T := Disc2HyperPoissonModel.truth μ.toNNReal
  have hT : T∈model := ⟨((μ.toNNReal:ℝ),0,0),Or.inl ⟨μ.toNNReal,rfl,rfl⟩⟩
  have hTpos (i : ℕ) : 0<(T:Measure ℕ).real {s.obs i ω} := by
    change 0<(poissonMeasure μ.toNNReal).real {s.obs i ω}
    rw [poissonMeasure_real_singleton]; positivity
  have H := loss_max hμ s hmax hT (fun i _ ↦ hTpos i)
  have h0 : loss s n ω T=0 := by
    unfold loss
    simp_rw [truth_log hμ]
    change (∑ i∈Finset.range n,(log ((poissonMeasure μ.toNNReal).real {s.obs i ω})-
      log ((poissonMeasure μ.toNNReal).real {s.obs i ω})))=0
    simp
  simpa [h0] using H

theorem rootN_tight {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    BoundedInProbability P (rootNError (fun n w ↦ effective μ (z n w)) (truth μ)) := by
  let κ := (Face.NBinom.positiveInformation hμ).curvature
  have hκ : 0<κ := (Face.NBinom.positiveInformation hμ).positive
  let U := normalizedScore s (score μ)
  let Y := rootNError (fun n w ↦ effective μ (z n w)) (truth μ)
  have ht := boundedInProbability_of_limit (Face.NBinom.score_clt hμ s)
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s (show 0<κ/4 by positivity)
  have hcons := tendstoInMeasure_iff_norm.mp (effective_consistent hμ s fit z hz hfit) r hr
  have hgood := Disc2HyperPoissonModel.good_event (show 0<μ.toNNReal by positivity) s fit
    (Disc2HyperPoissonModel.competitive_of_mle μ.toNNReal s fit hfit)
  let C (n : ℕ) := {w | r≤‖effective μ (z n w)-truth μ‖}
  let F (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) model (fit n w)}
  let B (n : ℕ) := {w | ¬good (fit n w)}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (C n)+(P (F n)+P (B n))) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hcons).add (hfit.add hgood)
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨K,hK,hKt⟩ := ht (η/2) hη2
  refine ⟨4*K/κ,by positivity,?_⟩
  filter_upwards [hKt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ)] with n htail hbad' hn
  let A := {w | K<‖U n w‖}
  have hU : P (A∪(((G n)ᶜ∪C n)∪(F n∪B n)))<η := by
    calc
      _≤P A+(P (G n)ᶜ+P (C n)+(P (F n)+P (B n))) :=
        (measure_union_le _ _).trans (add_le_add_right
          ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _))) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A∪(((G n)ᶜ∪C n)∪(F n∪B n))) ?_).trans_lt hU
  intro w hw
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,C,F,B,mem_setOf_eq,not_lt,not_le] at hnot
  let p := z n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have H := (hrel n w hn hnot.2.1.1 p (fit n w) (hz n w) hnot.2.2.2
    hnot.2.1.2.le (max_positive hμ s hnot.2.2.1)).1
  rw [he] at H
  have hmax := loss_nonpos hμ s hnot.2.2.1
  have hquad := (Face.NBinom.positiveInformation hμ).lower (Y n w)
  have hlin := (real_inner_le_norm (U n w) (Y n w)).trans
    (mul_le_mul_of_nonneg_right hnot.1 (norm_nonneg _))
  have hpos : 0<‖Y n w‖ := (show 0≤4*K/κ by positivity).trans_lt hw
  have H' := mul_lt_mul_of_pos_right ((div_lt_iff₀ hκ).mp hw) hpos
  change κ*‖Y n w‖^2≤_ at hquad
  unfold criterion at H
  change ⟪information μ (Y n w),Y n w⟫_ℝ/2-⟪U n w,Y n w⟫_ℝ-loss s n w (fit n w)≤_ at H
  nlinarith only [hmax,hquad,hlin,H,H']


#print axioms rootN_tight
#print axioms relative_event
#print axioms sample_bounds
#print axioms cell_bounds
end Asymptotics.Disc2HyperPoissonRate
end
