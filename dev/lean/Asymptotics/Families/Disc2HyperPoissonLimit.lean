module

public import Asymptotics.Families.Disc2HyperPoissonRate
import all Asymptotics.Families.Disc2HyperPoissonModel
import all Asymptotics.Families.Disc2HyperPoissonRate
import all Asymptotics.Face.NBinomUnconditional
import all Asymptotics.Families.HypergeometricCells
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal unitInterval InnerProductSpace
namespace Asymptotics.Disc2HyperPoissonLimit
open Face
open Face.NBinom (truth information score)
open Disc2HyperPoissonModel (Label Represents good model)
open Disc2HyperPoissonRate
local notation "V" => EuclideanSpace ℝ (Fin 2)

def cone : Set V := {v | v 1≤0}

def mesh (μ : ℝ) (n : ℕ) : Set V :=
  {h | ∃ z Q,Represents z Q ∧ good Q ∧ X μ z n=h}

theorem mesh_subset (μ : ℝ) (n : ℕ) : mesh μ n⊆cone := by
  rintro h ⟨z,Q,hz,hg,rfl⟩
  have H := Disc2HyperPoissonModel.good_chart hz hg
  change scale n*(-(z.2.1+z.2.2)-0)≤0
  exact mul_nonpos_of_nonneg_of_nonpos (scale_pos n).le (by linarith [H.2.1.1,H.2.2.1.1])

theorem scale_tendsto : Tendsto scale atTop atTop := by
  refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  exact (scale_eq hn).symm

theorem recover_mesh {μ : ℝ} (hμ : 0<μ) (y : V) (hy : y∈cone) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ n : ℕ in atTop,∃ v∈mesh μ n,dist v y<ε := by
  have hy1 : y 1≤0 := hy
  rcases eq_or_lt_of_le hy1 with h0|hneg
  · let M n := μ+y 0/scale n
    have hM : Tendsto M atTop (𝓝 μ) := by
      simpa [M] using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop scale_tendsto :
        Tendsto (fun n : ℕ ↦ y 0/scale n) atTop (𝓝 0))
    filter_upwards [hM.eventually (Ioi_mem_nhds hμ)] with n hn
    have hMn : 0<M n := hn
    let Q := Disc2HyperPoissonModel.truth (M n).toNNReal
    let z : Label := (M n,0,0)
    have hz : Represents z Q := Or.inl ⟨(M n).toNNReal,by simp [z,Real.coe_toNNReal _ hMn.le],rfl⟩
    have hg : good Q := Disc2HyperPoissonModel.truth_good (by positivity)
    have he : X μ z n=y := by
      ext i
      fin_cases i
      · change scale n*(M n-μ^2*(0+0)-μ)=y 0
        unfold M
        field_simp [(scale_pos n).ne'] <;> ring
      · change scale n*(-(0+0)-0)=y 1
        simp [h0]
    exact ⟨y,⟨z,Q,hz,hg,he⟩,by simpa using hε⟩
  · let c := -(y 1)
    have hc : 0<c := neg_pos.mpr hneg
    let d := c⁻¹
    have hd : 0<d := inv_pos.mpr hc
    let N n := Nat.ceil (d*scale n)
    let M n := μ+(y 0+μ^2*c)/scale n
    have hM : Tendsto M atTop (𝓝 μ) := by
      simpa [M] using tendsto_const_nhds.add (tendsto_const_nhds.div_atTop scale_tendsto :
        Tendsto (fun n : ℕ ↦ (y 0+μ^2*c)/scale n) atTop (𝓝 0))
    have hN : Tendsto (fun n : ℕ ↦ (N n:ℝ)/scale n) atTop (𝓝 d) :=
      (tendsto_nat_ceil_mul_div_atTop hd.le).comp scale_tendsto
    have hNbig : ∀ᶠ n : ℕ in atTop,2≤N n := by
      filter_upwards [scale_tendsto.eventually (eventually_gt_atTop (2/d))] with n hn
      have H := (div_lt_iff₀ hd).mp hn
      have H' := Nat.le_ceil (d*scale n)
      exact_mod_cast (show (2:ℝ)≤N n by unfold N; linarith)
    have hInv : Tendsto (fun n : ℕ ↦ scale n*(N n:ℝ)⁻¹) atTop (𝓝 c) := by
      have H := hN.inv₀ hd.ne'
      have he : d⁻¹=c := by unfold d; simp
      rw [he] at H
      refine H.congr' ?_
      filter_upwards [hNbig] with n hn
      have hN0 : (N n:ℝ)≠0 := by exact_mod_cast (show N n≠0 by omega)
      field_simp [hN0,(scale_pos n).ne']
    let v n : V := X μ (M n,(N n:ℝ)⁻¹,0) n
    have hv : Tendsto v atTop (𝓝 y) := by
      have hv' : Tendsto (fun n : ℕ ↦ fun i : Fin 2 ↦ v n i) atTop (𝓝 (fun i : Fin 2 ↦ y i)) := by
        apply tendsto_pi_nhds.mpr
        intro i
        fin_cases i
        · have H := (hInv.const_mul (-μ^2)).const_add (y 0+μ^2*c)
          have he : y 0+μ^2*c+-μ^2*c=y 0 := by ring
          rw [he] at H
          refine H.congr ?_
          intro n
          change y 0+μ^2*c+-μ^2*(scale n*(N n:ℝ)⁻¹)=
            scale n*(M n-μ^2*((N n:ℝ)⁻¹+0)-μ)
          unfold M
          field_simp [(scale_pos n).ne'] <;> ring
        · have H := hInv.neg
          change Tendsto _ atTop (𝓝 (-(c))) at H
          rw [show -c=y 1 by unfold c; ring] at H
          refine H.congr ?_
          intro n
          change -(scale n*(N n:ℝ)⁻¹)=scale n*(-((N n:ℝ)⁻¹+0)-0)
          ring
      exact (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.tendsto.comp hv'
    filter_upwards [hM.eventually (Ioi_mem_nhds hμ),hNbig, hv.eventually (Metric.ball_mem_nhds y hε)] with n hMn hn hdist
    have hN0 : 0<(N n:ℝ) := by exact_mod_cast (show 0<N n by omega)
    have hMn' : 0<M n := hMn
    let p : I := ⟨M n/(N n+M n),by positivity,(div_le_one (by positivity)).mpr (by linarith)⟩
    have hp : (p:ℝ)∈Ioo 0 1 := ⟨by unfold p; positivity,(div_lt_one (by positivity)).mpr (by linarith)⟩
    let Q : ProbabilityMeasure ℕ := ⟨binomial (N n) p,inferInstance⟩
    have hQ : good Q := by
      intro k hk
      change 0<(binomial (N n) p).real {k}
      rw [binomial_real_singleton]
      have hch : (0:ℝ)<(N n).choose k := by exact_mod_cast Nat.choose_pos (by omega : k≤N n)
      positivity [hp.1,sub_pos.mpr hp.2]
    have hz : Represents (M n,(N n:ℝ)⁻¹,0) Q := by
      refine Or.inr (Or.inl ⟨N n,p,?_,rfl⟩)
      congr 1
      change M n=(N n:ℝ)*(M n/(N n+M n))/(1-M n/(N n+M n))
      field_simp [hN0.ne',show (N n:ℝ)+M n≠0 by positivity] <;> ring
    exact ⟨v n,⟨_,Q,hz,hQ,rfl⟩,hdist⟩

theorem support_collar {z : Label} {Q : ProbabilityMeasure ℕ} (hz : Represents z Q)
    (hg : good Q) (k : ℕ) (hc : (k:ℝ)*(z.2.1+z.2.2)≤1/4) :
    0<(Q:Measure ℕ).real {k} := by
  rcases hz with ⟨μ,rfl,rfl⟩|⟨d,p,rfl,hQ⟩|⟨N,K,d,rfl,rfl⟩
  · have H := Disc2HyperPoissonModel.good_chart (Or.inl ⟨μ,rfl,rfl⟩) hg
    change 0<(poissonMeasure μ).real {k}
    rw [poissonMeasure_real_singleton]
    positivity [H.1]
  · change (Q:Measure ℕ)=binomial d p at hQ
    have hgood : ∀ j≤2,0<(binomial d p).real {j} := by simpa [good,hQ] using hg
    obtain ⟨hd,hp⟩ := Disc2HyperPoissonModel.binomial_cells p hgood
    have hd0 : 0<(d:ℝ) := by exact_mod_cast (show 0<d by omega)
    have hk : k≤d := by
      change (k:ℝ)*((d:ℝ)⁻¹+0)≤1/4 at hc
      rw [add_zero,← div_eq_mul_inv] at hc
      have H := (div_le_iff₀ hd0).mp hc
      exact_mod_cast (show (k:ℝ)≤d by linarith)
    rw [hQ,binomial_real_singleton]
    have hch : (0:ℝ)<d.choose k := by exact_mod_cast Nat.choose_pos hk
    positivity [hp.1,sub_pos.mpr hp.2]
  · simp_rw [good,HypergeometricCells.law_mass] at hg
    have h0 := (HypergeometricCells.mass_pos_iff _ _ _ _).mp (hg 0 (by omega))
    have h2 := (HypergeometricCells.mass_pos_iff _ _ _ _).mp (hg 2 le_rfl)
    unfold UnivariateML.Hypergeometric.Compatible at h0 h2
    have hK : 0<(K:ℝ) := by exact_mod_cast (show 0<K.val by omega)
    have hd : 0<(d:ℝ) := by exact_mod_cast (show 0<d.val by omega)
    change (k:ℝ)*((K:ℝ)⁻¹+(d:ℝ)⁻¹)≤1/4 at hc
    have hK' : (k:ℝ)/(K:ℝ)≤1/4 := by rw [div_eq_mul_inv]; nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) k) (inv_nonneg.mpr hd.le)]
    have hd' : (k:ℝ)/(d:ℝ)≤1/4 := by rw [div_eq_mul_inv]; nlinarith [mul_nonneg (Nat.cast_nonneg (α:=ℝ) k) (inv_nonneg.mpr hK.le)]
    have hkK : k≤K.val := by have H := (div_le_iff₀ hK).mp hK'; exact_mod_cast (show (k:ℝ)≤K by linarith)
    have hkd : k≤d.val := by have H := (div_le_iff₀ hd).mp hd'; exact_mod_cast (show (k:ℝ)≤d by linarith)
    rw [HypergeometricCells.law_mass]
    apply (HypergeometricCells.mass_pos_iff _ _ _ _).mpr
    unfold UnivariateML.Hypergeometric.Compatible
    omega

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem count_event {μ : ℝ} (s : IIDSample P (poissonMeasure μ.toNNReal)) (T : ℝ) (hT : 0<T) :
    Tendsto (fun n ↦ P {w | ¬∀ i∈Finset.range n,(s.obs i w:ℝ)*T/scale n≤1/4}) atTop (𝓝 0) := by
  let g (k : ℕ) := (k:ℝ)^4
  have hg : Integrable g (poissonMeasure μ.toNNReal) := by
    simpa [g] using Face.NBinom.poly_integrable μ.toNNReal 1 0 0 0 0
  let m := ∫ k,g k ∂poissonMeasure μ.toNNReal
  let B := |m|+1
  have hB : 0<B := by unfold B; positivity
  have H := tendstoInMeasure_of_tendsto_ae (fun n ↦ (Face.NBinom.empirical_aemeasurable s g n).aestronglyMeasurable)
      (s.empiricalMean_tendsto_ae Measurable.of_discrete hg)
  have H' := tendstoInMeasure_iff_norm.mp H 1 one_pos
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H'
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ),(tendsto_natCast_atTop_atTop (R:=ℝ)).eventually
    (eventually_gt_atTop (256*B*T^4))] with n hn hn'
  apply measure_mono
  intro w hw
  by_contra! h
  have hE : empiricalMean s g n w≤B := by
    change ¬1≤‖empiricalMean s g n w-m‖ at h
    rw [Real.norm_eq_abs,not_le] at h
    unfold B
    linarith [(abs_lt.mp h).2,le_abs_self m]
  apply hw
  intro i hi
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hsum : (∑ j∈Finset.range n,g (s.obs j w))≤(n:ℝ)*B := by
    change (n:ℝ)⁻¹*(∑ j∈Finset.range n,g (s.obs j w))≤B at hE
    rw [← div_eq_inv_mul] at hE
    exact (div_le_iff₀ hnR).mp hE |>.trans_eq (by ring)
  have H := (Finset.single_le_sum (f:=fun j ↦ g (s.obs j w)) (fun j _ ↦ by unfold g; positivity) hi).trans hsum
  let y := (s.obs i w:ℝ)
  change y^4≤_ at H
  have hs : 0<scale n := scale_pos n
  by_contra! hh
  have hY := (lt_div_iff₀ hs).mp hh
  have hpow := pow_lt_pow_left₀ hY (by positivity) (by decide : (4:ℕ)≠0)
  have hs2 : (scale n)^2=(n:ℝ) := by rw [scale_eq hn,sq_sqrt (by positivity)]
  have he : (1/4*scale n)^4=(n:ℝ)^2/256 := by
    rw [mul_pow,show (scale n)^4=((scale n)^2)^2 by ring,hs2]
    ring
  rw [he,mul_pow] at hpow
  have H'' := mul_le_mul_of_nonneg_right H (pow_nonneg hT.le 4)
  nlinarith [mul_pos hnR (show 0<(n:ℝ)-256*B*T^4 by linarith)]

/-- Uniform approximation of the finite-support likelihood on every bounded
root-n window, including actual fitted and actual mesh competitors. -/
theorem approximate_fit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : ℕ→Ω→Label)
    (hz : ∀ n w,Represents (z n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    let Y := rootNError (fun n w ↦ effective μ (z n w)) (truth μ)
    let U := normalizedScore s (score μ)
    ∀ S>0,∀ ε>0,Tendsto (fun n ↦ P {w | ¬(Y n w∈mesh μ n ∧
      ∀ v∈mesh μ n,‖v‖≤S → criterion (information μ) (U n w) (Y n w)≤
        criterion (information μ) (U n w) v+ε)}) atTop (𝓝 0) := by
  dsimp only
  intro S hS ε hε
  let Y := rootNError (fun n w ↦ effective μ (z n w)) (truth μ)
  let U := normalizedScore s (score μ)
  let Q (n : ℕ) (w : Ω) := criterion (information μ) (U n w)
  have ht := rootN_tight hμ s fit z hz hfit
  have hgood := Disc2HyperPoissonModel.good_event (show 0<μ.toNNReal by positivity) s fit
    (Disc2HyperPoissonModel.competitive_of_mle μ.toNNReal s fit hfit)
  refine tendsto_order.2 ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hRt⟩ := ht (η/2) hη2
  let T := max R S+1
  have hT : 0<T := by dsimp [T]; linarith [le_max_left R S]
  let δ := ε/(4*T^2)
  have hδ : 0<δ := by unfold δ; positivity
  obtain ⟨r,hr,G,hG,hrel⟩ := relative_event hμ s hδ
  let A (n : ℕ) := {w | R<‖Y n w‖}
  let B (n : ℕ) := {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w)) model (fit n w)}
  let C (n : ℕ) := {w | ¬good (fit n w)}
  let D (n : ℕ) := {w | ¬∀ i∈Finset.range n,(s.obs i w:ℝ)*T/scale n≤1/4}
  have hbad : Tendsto (fun n ↦ P (G n)ᶜ+P (B n)+(P (C n)+P (D n))) atTop (𝓝 0) := by
    simpa only [add_zero] using (hG.add hfit).add (hgood.add (count_event s T hT))
  filter_upwards [hRt,hbad.eventually (Iio_mem_nhds hη2),eventually_gt_atTop (0:ℕ),
    scale_tendsto.eventually (eventually_gt_atTop (T/r))] with n htail hbad' hn hsmall
  have hU : P (A n∪(((G n)ᶜ∪B n)∪(C n∪D n)))<η := by
    calc
      _≤P (A n)+(P (G n)ᶜ+P (B n)+(P (C n)+P (D n))) :=
        (measure_union_le _ _).trans (add_le_add_right
          ((measure_union_le _ _).trans (add_le_add (measure_union_le _ _) (measure_union_le _ _))) _)
      _<η/2+η/2 := ENNReal.add_lt_add htail hbad'
      _=η := ENNReal.add_halves _
  refine (measure_mono (t:=A n∪(((G n)ᶜ∪B n)∪(C n∪D n))) ?_).trans_lt hU
  intro w hfail
  by_contra hnot
  simp only [mem_union,mem_compl_iff,not_or,not_not,A,B,C,D,mem_setOf_eq,not_lt] at hnot
  have H (p : Label) (q : ProbabilityMeasure ℕ) (hp : Represents p q) (hq : good q) (hnorm : ‖X μ p n‖≤T) :
      |loss s n w q-Q n w (X μ p n)|≤ε/4 := by
    have he : ‖X μ p n‖=scale n*‖effective μ p-truth μ‖ := by
      unfold X; rw [norm_smul,Real.norm_of_nonneg (scale_pos n).le]
    have hnear : ‖effective μ p-truth μ‖≤r := by
      have H := (div_lt_iff₀ hr).mp hsmall
      rw [he] at hnorm
      exact (le_of_lt (lt_of_mul_lt_mul_left (lt_of_le_of_lt hnorm (by simpa [mul_comm] using H)) (scale_pos n).le))
    have hc := (coordinate_bounds μ hp hq).2.2.1
    have hcollar (i : ℕ) (hi : i∈Finset.range n) : (s.obs i w:ℝ)*(p.2.1+p.2.2)≤1/4 := by
      have hR : ‖effective μ p-truth μ‖≤T/scale n := by
        apply (le_div_iff₀ (scale_pos n)).mpr
        rwa [mul_comm,← he]
      exact (mul_le_mul_of_nonneg_left (hc.trans hR) (by positivity)).trans (by
        rw [← mul_div_assoc]; exact hnot.2.2.2 i hi)
    have hpos i hi := support_collar hp hq (s.obs i w) (hcollar i hi)
    have HH := (hrel n w hn hnot.2.1.1 p q hp hq hnear hpos).2 hcollar
    refine HH.trans ?_
    calc
      _≤δ*T^2 := mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hnorm 2) hδ.le
      _=ε/4 := by unfold δ; field_simp
  let p := z n w
  have he : X μ p n=Y n w := by unfold X Y rootNError; rw [scale_eq hn]
  have hX : ‖X μ p n‖≤T := by rw [he]; exact hnot.1.trans (by dsimp [T]; linarith [le_max_left R S])
  have HX := H p (fit n w) (hz n w) hnot.2.2.1 hX
  rw [he] at HX
  apply hfail
  constructor
  · exact ⟨p,fit n w,hz n w,hnot.2.2.1,he⟩
  · intro v hv hvs
    obtain ⟨p',q',hp',hq',he'⟩ := hv
    have hnorm' : ‖X μ p' n‖≤T := by rw [he']; exact hvs.trans (by dsimp [T]; linarith [le_max_right R S])
    have HV := H p' q' hp' hq' hnorm'
    rw [he'] at HV
    have hpos (i : ℕ) (hi : i∈Finset.range n) : 0<(q':Measure ℕ).real {s.obs i w} := by
      apply support_collar hp' hq'
      have hc := (coordinate_bounds μ hp' hq').2.2.1
      have hx : scale n*‖effective μ p'-truth μ‖≤T := by
        simpa [X,norm_smul,Real.norm_eq_abs,abs_of_pos (scale_pos n)] using hnorm'
      have hR : ‖effective μ p'-truth μ‖≤T/scale n := (le_div_iff₀ (scale_pos n)).mpr (by simpa [mul_comm] using hx)
      exact (mul_le_mul_of_nonneg_left (hc.trans hR) (by positivity)).trans (by rw [← mul_div_assoc]; exact hnot.2.2.2 i hi)
    have hopt := loss_max hμ s hnot.2.1.2 (show q'∈model from ⟨p',hp'⟩) hpos
    change Q n w (Y n w)≤Q n w v+ε
    linarith [(abs_le.mp HX).1,(abs_le.mp HV).2]

noncomputable def projection (μ : ℝ) (g : V) : V :=
  WithLp.toLp 2 ![μ*g 0,min 0 (2*g 1/μ^2)]

theorem projection_continuous (μ : ℝ) : Continuous (projection μ) := by
  unfold projection
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i; fin_cases i <;> simp <;> fun_prop

theorem projection_unique {μ : ℝ} (hμ : 0<μ) (g x : V) (hx : x∈cone)
    (hm : ∀ y∈cone,criterion (information μ) g x≤criterion (information μ) g y) :
    x=projection μ g := by
  let b := projection μ g
  have hb : b∈cone := by unfold b projection cone; simp
  have hI := Face.NBinom.positiveInformation hμ
  have hconv : Convex ℝ cone := by
    intro a ha b hb x y hx hy _
    change x*a 1+y*b 1≤0
    exact add_nonpos (mul_nonpos_of_nonneg_of_nonpos hx ha) (mul_nonpos_of_nonneg_of_nonpos hy hb)
  have hmin : IsMinOn (criterion (information μ) g) cone b := by
    intro y hy
    have hb0 : b 0=μ*g 0 := rfl
    have hb1 : b 1=min 0 (2*g 1/μ^2) := rfl
    have hy1 : y 1≤0 := hy
    change criterion (information μ) g b≤criterion (information μ) g y
    unfold criterion
    rw [Face.NBinom.information_inner,Face.NBinom.information_inner,PiLp.inner_apply,PiLp.inner_apply,Fin.sum_univ_two,Fin.sum_univ_two]
    simp only [RCLike.inner_apply,conj_trivial,hb0,hb1]
    by_cases h : 2*g 1/μ^2≤0
    · rw [min_eq_right h]
      field_simp [hμ.ne']
      nlinarith [sq_nonneg (y 0-μ*g 0),sq_nonneg (μ^2*y 1-2*g 1)]
    · rw [min_eq_left (le_of_not_ge h)]
      have hg : 0≤g 1 := by have HH := (div_pos_iff.mp (lt_of_not_ge h)); rcases HH with HH|HH <;> nlinarith [sq_pos_of_pos hμ]
      field_simp [hμ.ne']
      nlinarith [sq_nonneg (y 0-μ*g 0),mul_nonpos_of_nonneg_of_nonpos hg hy1,
        mul_nonneg (sq_nonneg μ) (sq_nonneg (y 1))]
  exact argmax_unique hconv hI hx hb hm hmin

/-- Actual global hypergeometric/closure fit at a positive Poisson law.
The reported coordinates are the first-ratio shear and negative combined
inverse margin; the separately labeled margins do not enter the LAN law. -/
theorem mle_limit {μ : ℝ} (hμ : 0<μ) (s : IIDSample P (poissonMeasure μ.toNNReal))
    (fit : ℕ→Ω→ProbabilityMeasure ℕ) (z : EstimatorSequence Ω Label)
    (hz : ∀ n w,Represents (z.estimate n w) (fit n w))
    (hfit : Tendsto (fun n ↦ P {w | ¬IsMaxOn (Lattice.massLikelihood (fun i : Fin n ↦ s.obs i w))
      model (fit n w)}) atTop (𝓝 0)) :
    TendstoInDistribution (rootNError (fun n w ↦ effective μ (z.estimate n w)) (truth μ))
      atTop (projection μ) (fun _ ↦ P) (multivariateGaussian 0 (Face.NBinom.scoreCovariance μ)) := by
  have hcoord : Continuous (fun v : V ↦ v 1) := by fun_prop
  have hC : IsClosed cone := isClosed_le hcoord continuous_const
  apply RateupMeshTransfer.mesh_limit hC (mesh μ) (Eventually.of_forall (mesh_subset μ))
    (fun y hy ε hε ↦ recover_mesh hμ y hy hε)
    (continuous_criterion (information μ)) (normalizedScore s (score μ)) _
    (Face.NBinom.score_clt hμ s)
  · intro n
    have hc : Continuous (effective μ) := by
      unfold effective
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      apply continuous_pi
      intro i; fin_cases i <;> simp <;> fun_prop
    exact (((hc.measurable.comp (z.measurable_estimate n)).sub_const _).const_smul (sqrt (n:ℝ))).aemeasurable
  · exact rootN_tight hμ s fit z.estimate hz hfit
  · exact approximate_fit hμ s fit z.estimate hz hfit
  · exact (projection_continuous μ).measurable
  · exact ae_of_all _ fun g x hx hm ↦ projection_unique hμ g x hx hm

#print axioms mle_limit
#print axioms approximate_fit
end Asymptotics.Disc2HyperPoissonLimit
end
