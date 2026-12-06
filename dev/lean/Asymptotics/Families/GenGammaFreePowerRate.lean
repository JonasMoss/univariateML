module

public import Asymptotics.Families.GenGammaFreePowerConfine
public import Asymptotics.Families.PowerLayerWidthBounds
import all UnivariateML.Family.Endpoint

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenGammaFreePowerRate

noncomputable def fromKernel (k A v : ℝ) : GenGamma.Parameter :=
    WithLp.toLp 2 ![v+k/A*log k,sqrt k/A,1/sqrt k]

theorem fromKernel_domain {k A v : ℝ} (hk : 0<k) (hA : 0<A) :
    fromKernel k A v∈GenGamma.domain := div_pos (sqrt_pos.mpr hk) hA

theorem fromKernel_logDensity {k A : ℝ} (hk : 0<k) (hA : 0<A) (v y : ℝ) :
    GenGamma.logDensity y (fromKernel k A v)=GammaPowerLayer.kernel k (A/k) v y := by
  change UnivariateML.GenGammaTwoPoint.logDensity (v+k/A*log k) (sqrt k/A) (1/sqrt k) y=_
  rw [GammaPowerLayer.gengamma_physical_shift hk hA (by norm_num : |(1:ℝ)|=1),
    one_mul,one_mul,add_sub_cancel_right]

theorem toKernel {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) (hQ : 0<p 2) (y : ℝ) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let v := p 0-k/A*log k
    GenGamma.logDensity y p=GammaPowerLayer.kernel k (A/k) v y := by
  intro k A v
  have hσ : 0<p 1 := hp
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hs : sqrt k=(p 2)⁻¹ := by
    unfold k
    rw [one_div,sqrt_inv,sqrt_sq_eq_abs,abs_of_pos hQ]
  have he : fromKernel k A v=p := by
    apply WithLp.ofLp_injective
    funext i
    fin_cases i
    · change v+k/A*log k=p 0
      unfold v; ring
    · change sqrt k/A=p 1
      rw [hs]; dsimp [A]; field_simp
    · change 1/sqrt k=p 2
      rw [hs,one_div,inv_inv]
  rw [← he]
  exact fromKernel_logDensity hk hA v y

/-- All-free finite maxima must dominate every feasible sharp wall
height, including at a sample contact. -/
theorem dominates_sharp {n : ℕ} (y : Fin n → ℝ) {p : GenGamma.Parameter}
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain, 0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    {A M : ℝ} (hA : 0<A) (hM : ∀ i,y i≤M) :
    (∑ i,(log A+A*(y i-M)))≤∑ i,GenGamma.logDensity (y i) p := by
  let q (k : ℝ) := GenGammaHeldLayerLimit.signedPar M 1 (GenGammaHeldLayerLimit.par k A)
  have h (i : Fin n) : Tendsto (fun k : ℝ ↦ GenGamma.logDensity (y i) (q k)) (𝓝[>] 0)
      (𝓝 (log A+A*(y i-M))) := by
    have H := GenGammaHeldLayerLimit.sharp_path hA (sub_nonneg.mpr (hM i))
    refine (show Tendsto _ _ (𝓝 (log A+A*(y i-M))) from by convert H using 1 <;> ring).congr (fun k ↦ ?_)
    unfold q
    have h := GenGammaHeldLayerLimit.signedPar_logDensity (Or.inl rfl) M (M-y i)
      (GenGammaHeldLayerLimit.par_location k A)
    rw [show M-1*(M-y i)=y i by ring] at h
    exact h.symm
  apply le_of_tendsto (tendsto_finsetSum Finset.univ (fun i _ ↦ h i))
  filter_upwards [self_mem_nhdsWithin] with k (hk:0<k)
  exact hfit (hpos (q k) (GenGammaHeldLayerLimit.par_domain hk hA)
    (by change 0<1*(1/sqrt k); positivity))

theorem profile_nonneg {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let b := A/k
    0≤(n:ℝ)*GammaPowerLayer.normalizer k -
      (n:ℝ)*k*log (GammaPowerLayer.layerSum y M b / ((n:ℝ)*k))-(n:ℝ)*k := by
  intro k A b
  let v := p 0-k/A*log k
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hσ : 0<p 1 := hp
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hb : 0<b := div_pos hA hk
  have hkb : k*b=A := by dsimp [b]; field_simp
  have H := dominates_sharp y hpos hfit hA hM
  have hEq (i : Fin n) : GenGamma.logDensity (y i) p=GammaPowerLayer.kernel k b v (y i) :=
    toKernel hp hQ (y i)
  simp_rw [hEq] at H
  have hprofile := GammaPowerLayer.kernel_profile hn y M hb hk v
  have hvalue := GammaPowerLayer.profile_value hn y M hb hk
  dsimp only at hprofile hvalue
  rw [hkb] at hvalue
  linarith [hprofile,hvalue,H]

noncomputable def criterion (d : ℝ) (p : GenGamma.Parameter) := GenGamma.logDensity (-d) p

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Tight n-scaled width at the all-free power wall, using the exact
all-free location profile rather than the held endpoint likelihood. -/
theorem width_rate_on {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)) := by
  let := isProbabilityMeasure_expMeasure ha
  obtain ⟨r₀,hr₀,hsmall⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r₀ at hr₀
  let r := min r₀ (1/40)
  have hr : 0<r := lt_min hr₀ (by norm_num)
  let R₀ := max 2 (1/r+1)
  have hR₀ : 0<R₀ := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  obtain ⟨G,hG,hnear⟩ := GenGammaFreePowerConfine.free_competitors_near ha s
    (a/100) R₀ (by positivity) hR₀
  let F (n : ℕ) : Set Ω := {ω | m.estimate n ω∈D ∧
    IsMaxOn (sampleLogLikelihood s criterion n ω) D (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  obtain ⟨Ge,hGe,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := G n∩F n∩Ge n
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hF) hGe
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hR : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (8400/(a*M))) atTop (𝓝 0) := by
    have ht : Tendsto (fun M : ℝ ↦ 8400/(a*M)) atTop (𝓝 0) := by
      refine (show Tendsto (fun M : ℝ ↦ 8400/a*M⁻¹) atTop (𝓝 0) from by
        simpa using tendsto_inv_atTop_zero.const_mul (8400/a)).congr (fun M ↦ by ring)
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp ht
  obtain ⟨M,hMp,hM⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (hR.eventually (Iio_mem_nhds hη2))).exists
  refine ⟨M,hMp.le,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ), hH.eventually (Iio_mem_nhds hη2)] with n hn hHn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let Bad : Set Ω := {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
    PowerLayerWidthBounds.layerSum s n w ω<(5/6)*(n:ℝ)*a*w}
  have hsub : {ω | M<‖(n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)‖}⊆(H n)ᶜ∪Bad := by
    intro ω hω
    by_cases hωH : ω∈H n
    · right
      let p := m.estimate n ω
      have hp : p∈GenGamma.domain := hD hωH.1.2.1
      let d : Fin n → ℝ := fun i ↦ s.obs i ω
      let y : Fin n → ℝ := fun i ↦ -d i
      have hd (i : Fin n) : 0<d i := (hobs n ω hωH.2).1 i
      have hy (i : Fin n) : y i≤0 := by dsimp [y]; linarith [hd i]
      have hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p := by
        intro q hq
        have h := hωH.1.2.2 hq
        simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood,y,d,criterion] using h
      have htrue := dominates_sharp y hpos hfit ha (M:=0) hy
      simp only [sub_zero,y,mul_neg,← sub_eq_add_neg] at htrue
      have hne := hnear n ω hn hωH.1.1 p hp htrue
      have hQ : 0<p 2 := hR₀.trans hne.1
      have hQ1 : 1<p 2 := (show 1<R₀ from (by norm_num : (1:ℝ)<2).trans_le (le_max_left _ _)).trans hne.1
      have hσ : 0<p 1 := hp
      let k := 1/(p 2)^2
      let A := 1/(p 1*p 2)
      let w := k/A
      have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
      have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
      have hw : 0<w := div_pos hk hA
      have hew : w=p 1/p 2 := by dsimp [w,k,A]; field_simp <;> ring
      have hkR : k≤r := by
        dsimp [k]
        apply (div_le_iff₀ (sq_pos_of_pos hQ)).mpr
        have hqδ : 1/r+1<p 2 := (le_max_right _ _).trans_lt hne.1
        have hqδ' : 1/r<(p 2)^2 := by nlinarith
        exact le_of_lt (by simpa [mul_comm] using (div_lt_iff₀ hr).mp hqδ')
      have hNorm := hsmall (show k∈Ioc 0 r₀ from ⟨hk,hkR.trans (min_le_left _ _)⟩)
      change GammaPowerLayer.normalizer k≤(3/4)*k at hNorm
      have hAlo : a/2≤A := by
        have H : |A-a|<a/100 := hne.2.2
        linarith [(abs_lt.mp H).1]
      have hAhi : A≤101*a/100 := by
        have H : |A-a|<a/100 := hne.2.2
        linarith [(abs_lt.mp H).2]
      have hkmax : k≤1/40 := hkR.trans (min_le_right _ _)
      have hwmax : a*w≤1/20 := by
        dsimp [w]; rw [← mul_div_assoc]
        apply (div_le_iff₀ hA).mpr
        nlinarith [mul_le_mul_of_nonneg_left hkmax ha.le]
      have hbig : M/(n:ℝ)≤w := by
        change M<‖(n:ℝ)*(p 1/p 2)‖ at hω
        rw [← hew,Real.norm_eq_abs,abs_of_pos (mul_pos hnR hw)] at hω
        exact (div_le_iff₀ hnR).mpr (by linarith [hω.le])
      refine ⟨w,hbig,hwmax,?_⟩
      by_contra! hbad
      obtain ⟨j,_,hmax⟩ := Finset.exists_max_image Finset.univ y
        ⟨⟨0,hn⟩,Finset.mem_univ _⟩
      let C := y j
      have hmax' (i : Fin n) : y i≤C := hmax i (Finset.mem_univ _)
      have hC : C≤0 := hy j
      let Z := GammaPowerLayer.layerSum y C (A/k)
      have hZ : 0<Z := Finset.sum_pos (fun i _ ↦ exp_pos _) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
      have hprof := profile_nonneg hn y hp hQ hpos hfit C hmax'
      change 0≤(n:ℝ)*GammaPowerLayer.normalizer k-(n:ℝ)*k*log (Z/((n:ℝ)*k))-(n:ℝ)*k at hprof
      have hnk : 0<(n:ℝ)*k := mul_pos hnR hk
      have hratio : log ((n:ℝ)*k/Z)≥1/4 := by
        rw [log_div hnk.ne' hZ.ne']
        have H := mul_le_mul_of_nonneg_left hNorm hnR.le
        rw [log_div hZ.ne' hnk.ne'] at hprof
        by_contra! h
        have h' := mul_lt_mul_of_pos_left h hnk
        nlinarith only [H,hprof,h']
      have hratio' : (5/4)*Z≤(n:ℝ)*k := by
        have h := log_le_sub_one_of_pos (div_pos hnk hZ)
        have H : (5/4:ℝ)≤(n:ℝ)*k/Z := by linarith
        exact (le_div_iff₀ hZ).mp H
      have hZlow : PowerLayerWidthBounds.layerSum s n w ω≤Z := by
        unfold Z PowerLayerWidthBounds.layerSum GammaPowerLayer.layerSum
        rw [← Fin.sum_univ_eq_sum_range]
        apply Finset.sum_le_sum
        intro i _
        unfold PowerLayerWidthBounds.mark
        apply exp_le_exp.mpr
        have he : -d i/w=(A/k)*y i := by dsimp [w,y]; field_simp <;> ring
        rw [he]
        exact mul_le_mul_of_nonneg_left (by linarith) (div_pos hA hk).le
      have hkw : k=A*w := by dsimp [w]; field_simp
      rw [hkw] at hratio'
      have H := mul_le_mul_of_nonneg_right hAhi (mul_pos hnR hw).le
      have hbad' : (5/6)*(n:ℝ)*a*w≤PowerLayerWidthBounds.layerSum s n w ω := hbad
      nlinarith only [hratio',hZlow,hbad',H,mul_pos (mul_pos hnR ha) hw]
    · exact Or.inl hωH
  calc
    _≤P ((H n)ᶜ∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P Bad := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hHn
      ((PowerLayerWidthBounds.uniform_lower_failure ha hMp s hn).trans_lt hM)
    _=η := ENNReal.add_halves _
theorem width_rate {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s criterion GenGamma.domain m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)) :=
  width_rate_on ha s subset_rfl (fun _ hp _ ↦ hp) m hm

/-- The finite global optimizer must have the exact profiled physical
log endpoint. -/
theorem profile_location_eq {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p) (M : ℝ) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let v := p 0-k/A*log k
    v=GammaPowerLayer.profileEndpoint y M (A/k) k := by
  intro k A v
  have hσ : 0<p 1 := hp
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  let b := A/k
  have hb : 0<b := div_pos hA hk
  have hfitV : IsMaxOn (fun z : ℝ ↦ ∑ i,GammaPowerLayer.kernel k b z (y i)) univ v := by
    intro z _
    have h := hfit (hpos (fromKernel k A z) (fromKernel_domain hk hA)
      (by change 0<1/sqrt k; positivity))
    change (∑ i,GenGamma.logDensity (y i) (fromKernel k A z))≤
      ∑ i,GenGamma.logDensity (y i) p at h
    simp_rw [fromKernel_logDensity hk hA, toKernel hp hQ] at h
    exact h
  have hder (i : Fin n) :
      HasDerivAt (fun z ↦ GammaPowerLayer.kernel k b z (y i)) (-k*b+b*exp (b*(y i-v))) v := by
    unfold GammaPowerLayer.kernel
    have hz := ((hasDerivAt_id v).const_sub (y i)).const_mul b
    have h := (((hz.const_mul k).const_add (log (k*b))).add_const
      (GammaPowerLayer.normalizer k)).sub hz.exp
    convert h using 1
    · funext z; simp [Pi.sub_apply,id_eq]; ring
    · simp [id_eq]; ring
  have H := (hfitV.isLocalMax univ_mem).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hder i))
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,
    nsmul_eq_mul,← Finset.mul_sum] at H
  have hsum : (∑ i,exp (b*(y i-v)))=(n:ℝ)*k := by
    apply (mul_left_cancel₀ hb.ne') 
    nlinarith only [H]
  have hfact : (∑ i,exp (b*(y i-v))) =
      exp (b*(M-v))*GammaPowerLayer.layerSum y M b := by
    unfold GammaPowerLayer.layerSum
    rw [Finset.mul_sum]
    apply Finset.sum_congr rfl
    intro i _
    rw [← exp_add]
    congr 1
    ring
  rw [hfact] at hsum
  have hR : 0<GammaPowerLayer.layerSum y M b :=
    Finset.sum_pos (fun i _ ↦ exp_pos _) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hlog := congrArg log hsum
  rw [log_mul (exp_pos _).ne' hR.ne',log_exp] at hlog
  unfold GammaPowerLayer.profileEndpoint
  rw [log_div hR.ne' (mul_pos hnR hk).ne']
  have he : b*(v-M)=log (GammaPowerLayer.layerSum y M b)-log ((n:ℝ)*k) := by linarith
  have hh : v-M=(log (GammaPowerLayer.layerSum y M b)-log ((n:ℝ)*k))/b :=
    (eq_div_iff hb.ne').mpr (by linarith)
  change v=M+(log (GammaPowerLayer.layerSum y M b)-log ((n:ℝ)*k))/b
  linarith only [hh]

/-- The exact contact profile lies between the sample extreme and an
explicit width multiple of it. The lower bound uses the attained
contact observation, not an approximation of its residual. -/
theorem profile_location_bounds {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ i,y i=M)
    {K : ℝ} (hK : 1≤K)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2))
    (hsize : (n:ℝ)*(1/(p 2)^2)≤K) :
    let k := 1/(p 2)^2
    let A := 1/(p 1*p 2)
    let w := k/A
    let v := p 0-w*log k
    M-w*log K≤v ∧ v≤M := by
  intro k A w v
  have hσ : 0<p 1 := hp
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hw : 0<w := div_pos hk hA
  have hnk : 0<(n:ℝ)*k := mul_pos (by exact_mod_cast hn) hk
  let R := GammaPowerLayer.layerSum y M (A/k)
  have hR : 1≤R := by
    obtain ⟨i,hi⟩ := hcontact
    have h := Finset.single_le_sum (f:=fun j : Fin n ↦ exp (A/k*(y j-M)))
      (fun j _ ↦ (exp_pos _).le) (Finset.mem_univ i)
    rw [hi,sub_self,mul_zero,exp_zero] at h
    exact h
  have hRp : 0<R := zero_lt_one.trans_le hR
  have hprof := profile_nonneg hn y hp hQ hpos hfit M hM
  change 0≤(n:ℝ)*GammaPowerLayer.normalizer k-(n:ℝ)*k*log (R/((n:ℝ)*k))-(n:ℝ)*k at hprof
  have hloghi : log (R/((n:ℝ)*k))≤0 := by
    by_contra! h
    have hh := mul_pos hnk h
    have hNN := mul_le_mul_of_nonneg_left hNorm (Nat.cast_nonneg n)
    nlinarith only [hprof,hh,hNN,hnk]
  have hloglo : -log K≤log (R/((n:ℝ)*k)) := by
    rw [log_div hRp.ne' hnk.ne']
    have hlog := log_le_log hnk hsize
    linarith [log_nonneg hR]
  have hloc := profile_location_eq hn y hp hQ hpos hfit M
  change v=GammaPowerLayer.profileEndpoint y M (A/k) k at hloc
  unfold GammaPowerLayer.profileEndpoint at hloc
  change v=M+log (R/((n:ℝ)*k))/(A/k) at hloc
  rw [show log (R/((n:ℝ)*k))/(A/k)=w*log (R/((n:ℝ)*k)) by dsimp [w]; field_simp <;> ring] at hloc
  constructor
  · linarith [mul_le_mul_of_nonneg_left hloglo hw.le]
  · linarith [mul_le_mul_of_nonneg_left hloghi hw.le]

/-- At bounded scaled shape the profile gain over its own sharp bulk
is bounded. Relative to the optimized sharp shape this yields the
ordinary quadratic scale for the surviving bulk rate. -/
theorem profile_bulk_gap {n : ℕ} (hn : 0<n) (y : Fin n → ℝ) {p : GenGamma.Parameter}
    (hp : p∈GenGamma.domain) (hQ : 0<p 2)
    {D : Set GenGamma.Parameter} (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p)
    (M : ℝ) (hM : ∀ i,y i≤M) (hcontact : ∃ i,y i=M)
    (hgap : 0<∑ i,(M-y i)) {K : ℝ} (hK : 1≤K)
    (hNorm : GammaPowerLayer.normalizer (1/(p 2)^2)≤(3/4)*(1/(p 2)^2))
    (hsize : (n:ℝ)*(1/(p 2)^2)≤K) :
    let A := 1/(p 1*p 2)
    let A₀ := (n:ℝ)/(∑ i,(M-y i))
    (n:ℝ)*(A/A₀-1-log (A/A₀))≤K*log K := by
  intro A A₀
  let k := 1/(p 2)^2
  let b := A/k
  let v := p 0-k/A*log k
  have hσ : 0<p 1 := hp
  have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
  have hA : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
  have hb : 0<b := div_pos hA hk
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hA₀ : 0<A₀ := div_pos hnR hgap
  have hnk : 0<(n:ℝ)*k := mul_pos hnR hk
  have hkb : k*b=A := by dsimp [b]; field_simp
  let R := GammaPowerLayer.layerSum y M b
  have hR : 1≤R := by
    obtain ⟨i,hi⟩ := hcontact
    have h := Finset.single_le_sum (f:=fun j : Fin n ↦ exp (b*(y j-M)))
      (fun j _ ↦ (exp_pos _).le) (Finset.mem_univ i)
    rw [hi,sub_self,mul_zero,exp_zero] at h
    exact h
  have hRp := zero_lt_one.trans_le hR
  have H := dominates_sharp y hpos hfit hA₀ hM
  have hEq (i : Fin n) : GenGamma.logDensity (y i) p=GammaPowerLayer.kernel k b v (y i) :=
    toKernel hp hQ (y i)
  simp_rw [hEq] at H
  have hprofile := GammaPowerLayer.kernel_profile hn y M hb hk v
  have hvalue := GammaPowerLayer.profile_value hn y M hb hk
  dsimp only at hprofile hvalue
  rw [hkb] at hvalue
  have hgain : (n:ℝ)*GammaPowerLayer.normalizer k-(n:ℝ)*k*log (R/((n:ℝ)*k))-(n:ℝ)*k ≤K*log K := by
    rw [log_div hRp.ne' hnk.ne']
    have hlog := log_le_log hnk hsize
    have hRlog := log_nonneg hR
    have hnC := mul_le_mul_of_nonneg_left hNorm hnR.le
    have hA := mul_le_mul_of_nonneg_left hlog hnk.le
    have hB := mul_le_mul_of_nonneg_right hsize (log_nonneg hK)
    nlinarith [mul_nonneg hnk.le hRlog]
  have hbulk : (∑ i,(log A₀+A₀*(y i-M)))-(∑ i,(log A+A*(y i-M)))≤K*log K := by
    linarith only [H,hprofile,hvalue,hgain]
  let T := ∑ i,(M-y i)
  have hT : A₀*T=n := div_mul_cancel₀ _ hgap.ne'
  have he (i : Fin n) : y i-M= -(M-y i) := by ring
  simp_rw [he] at hbulk
  simp only [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
    ← Finset.mul_sum,Finset.sum_neg_distrib] at hbulk
  change (n:ℝ)*log A₀+A₀*(-T)-((n:ℝ)*log A+A*(-T))≤K*log K at hbulk
  rw [log_div hA.ne' hA₀.ne']
  have hc : (n:ℝ)*(A/A₀)=A*T := by rw [← hT]; field_simp
  ring_nf at hbulk hc hT ⊢
  nlinarith only [hbulk,hT,hc]

theorem quadratic_gap_bound {n : ℕ} {A A₀ a K : ℝ} (ha : 0<a) (hA : 0<A)
    (hAhi : A≤2*a) (hA₀lo : a/2≤A₀) (hA₀hi : A₀≤2*a) (hK : 1≤K)
    (hgap : (n:ℝ)*(A/A₀-1-log (A/A₀))≤K*log K) :
    sqrt (n:ℝ)*|A-A₀|≤6*a*sqrt (K*log K) := by
  have hA₀ : 0<A₀ := (half_pos ha).trans_le hA₀lo
  let q := A/A₀
  have hq : 0<q := div_pos hA hA₀
  have hq4 : q≤4 := by
    apply (div_le_iff₀ hA₀).mpr
    linarith
  have hs : 0<sqrt q := sqrt_pos.mpr hq
  have hs2 : sqrt q≤2 := by
    have h := sqrt_le_sqrt hq4
    rw [show sqrt (4:ℝ)=2 by norm_num] at h
    exact h
  have hsq := sq_sqrt hq.le
  have hlog := log_le_sub_one_of_pos hs
  rw [log_sqrt hq.le] at hlog
  have hcurv : (sqrt q-1)^2≤q-1-log q := by nlinarith [hsq]
  have h := (mul_le_mul_of_nonneg_left hcurv (Nat.cast_nonneg n)).trans hgap
  have hK0 : 0≤K*log K := mul_nonneg (zero_le_one.trans hK) (log_nonneg hK)
  have hbd : sqrt (n:ℝ)*|sqrt q-1|≤sqrt (K*log K) := by
    have he : (sqrt (n:ℝ)*|sqrt q-1|)^2≤(sqrt (K*log K))^2 := by
      rw [mul_pow,sq_sqrt (Nat.cast_nonneg n),sq_abs,sq_sqrt hK0]
      exact h
    nlinarith only [he,show 0≤sqrt (n:ℝ)*|sqrt q-1| by positivity,sqrt_nonneg (K*log K)]
  have he : |A-A₀|=A₀*(sqrt q+1)*|sqrt q-1| := by
    have hq' : A-A₀=A₀*(sqrt q+1)*(sqrt q-1) := by
      rw [mul_assoc,show (sqrt q+1)*(sqrt q-1)=q-1 by nlinarith [hsq]]
      unfold q
      field_simp
    rw [hq',abs_mul,abs_mul,abs_of_pos hA₀,abs_of_pos (by positivity : 0<sqrt q+1)]
  rw [he,show sqrt (n:ℝ)*(A₀*(sqrt q+1)*|sqrt q-1|)=
    (A₀*(sqrt q+1))*(sqrt (n:ℝ)*|sqrt q-1|) by ring]
  apply mul_le_mul _ hbd (by positivity) (by positivity)
  nlinarith [mul_le_mul_of_nonneg_left (show sqrt q+1≤3 by linarith) hA₀.le,
    mul_le_mul_of_nonneg_right hA₀hi (by norm_num : (0:ℝ)≤3)]

noncomputable def physicalEndpoint (p : GenGamma.Parameter) :=
    p 0-(p 1/p 2)*log (1/(p 2)^2)

noncomputable def bulkRate (p : GenGamma.Parameter) := 1/(p 1*p 2)

/-- All three natural coordinates of global finite competitors have
the stated rates: width and physical log endpoint at n, bulk exponent
at root n. This theorem does not identify the nonregular argmax law. -/
theorem joint_rates_on {a : ℝ} (ha : 0<a) (s : IIDSample P (expMeasure a))
    {D : Set GenGamma.Parameter} (hD : D⊆GenGamma.domain)
    (hpos : ∀ p∈GenGamma.domain,0<p 2 → p∈D)
    (m : EstimatorSequence Ω GenGamma.Parameter)
    (hm : MaximizesInProbability s criterion D m) :
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)) ∧
    BoundedInProbability P (fun n ω ↦ (n:ℝ)*physicalEndpoint (m.estimate n ω)) ∧
    BoundedInProbability P (rootNError (fun n ω ↦ bulkRate (m.estimate n ω)) a) := by
  let := isProbabilityMeasure_expMeasure ha
  have hWidth := width_rate_on ha s hD hpos m hm
  have hMin := boundedInProbability_of_limit (Threshold.exponential_min_limit ha s)
  have hBulk := boundedInProbability_of_limit (Threshold.exponential_shape_limit ha s)
  obtain ⟨r₀,hr₀,hsmall⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r₀ at hr₀
  let R₀ := max 2 (1/r₀+1)
  have hR₀ : 0<R₀ := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  obtain ⟨G,hG,hnear⟩ := GenGammaFreePowerConfine.free_competitors_near ha s a R₀ ha hR₀
  let F (n : ℕ) : Set Ω := {ω | m.estimate n ω∈D ∧
    IsMaxOn (sampleLogLikelihood s criterion n ω) D (m.estimate n ω)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  obtain ⟨Ge,hGe,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := G n∩F n∩Ge n
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG hF) hGe
  let X (n : ℕ) (ω : Ω) := (n:ℝ)*physicalEndpoint (m.estimate n ω)
  let Y := rootNError (fun n ω ↦ bulkRate (m.estimate n ω)) a
  have hBoth : BoundedInProbability P (fun n ω ↦ max ‖X n ω‖ ‖Y n ω‖) := by
    intro η hη
    have hη4 : 0<η/4 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
    obtain ⟨Rw,hRw,hW⟩ := hWidth (η/4) hη4
    obtain ⟨Rm,hRm,hM⟩ := hMin (η/4) hη4
    obtain ⟨Ra,hRa,hA⟩ := hBulk (η/4) hη4
    let W := Rw+1
    let K := max 1 (2*a*W)
    have hWpos : 0<W := by dsimp [W]; linarith
    have hK : 1≤K := le_max_left _ _
    have hKlog : 0≤log K := log_nonneg hK
    let R := max (Rm+W*log K) (Ra+6*a*sqrt (K*log K))
    have hR : 0≤R := (by dsimp [W]; positivity : 0≤Rm+W*log K).trans (le_max_left _ _)
    refine ⟨R,hR,?_⟩
    have hsqrt := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R:=ℝ))
    filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη4),
      hW,hM,hA,hsqrt.eventually (eventually_gt_atTop (2*Ra/a))] with n hn hHn hWn hMn hAn hnlarge
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have hs : 0<sqrt (n:ℝ) := sqrt_pos.mpr hnR
    let Bw := {ω | Rw<‖(n:ℝ)*(m.estimate n ω 1/m.estimate n ω 2)‖}
    let Bm := {ω | Rm<‖(n:ℝ)*Threshold.sampleMin s n ω‖}
    let Ba := {ω | Ra<‖rootNError (Threshold.exponentialShape s) a n ω‖}
    have hsub : {ω | R<‖max ‖X n ω‖ ‖Y n ω‖‖}⊆(H n)ᶜ∪Bw∪Bm∪Ba := by
      intro ω hω
      by_contra! hnot
      have hωH : ω∈H n := by by_contra! hh; exact hnot (Or.inl (Or.inl (Or.inl hh)))
      have hwbad : ω∉Bw := fun h ↦ hnot (Or.inl (Or.inl (Or.inr h)))
      have hmbad : ω∉Bm := fun h ↦ hnot (Or.inl (Or.inr h))
      have habad : ω∉Ba := fun h ↦ hnot (Or.inr h)
      let p := m.estimate n ω
      have hp : p∈GenGamma.domain := hD hωH.1.2.1
      let d : Fin n → ℝ := fun i ↦ s.obs i ω
      let y : Fin n → ℝ := fun i ↦ -d i
      have hd (i : Fin n) : 0<d i := (hobs n ω hωH.2).1 i
      have hy (i : Fin n) : y i≤0 := by dsimp [y]; linarith [hd i]
      have hfit : IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (y i) p) D p := by
        intro q hq
        have h := hωH.1.2.2 hq
        simpa only [sampleLogLikelihood_eq_fin,finLogLikelihood,y,d,criterion] using h
      have htrue := dominates_sharp y hpos hfit ha (M:=0) hy
      simp only [sub_zero,y,mul_neg,← sub_eq_add_neg] at htrue
      have hne := hnear n ω hn hωH.1.1 p hp htrue
      have hQ : 0<p 2 := hR₀.trans hne.1
      have hQ1 : 1<p 2 := (show 1<R₀ from (by norm_num : (1:ℝ)<2).trans_le (le_max_left _ _)).trans hne.1
      have hσ : 0<p 1 := hp
      let k := 1/(p 2)^2
      let A := 1/(p 1*p 2)
      let w := k/A
      let v := p 0-w*log k
      have hk : 0<k := one_div_pos.mpr (sq_pos_of_pos hQ)
      have hApos : 0<A := one_div_pos.mpr (mul_pos hσ hQ)
      have hw : 0<w := div_pos hk hApos
      have hew : w=p 1/p 2 := by dsimp [w,k,A]; field_simp
      have hAhi : A≤2*a := by
        have H : |A-a|<a := hne.2.2
        linarith [(abs_lt.mp H).2]
      have hkR : k≤r₀ := by
        dsimp [k]
        apply (div_le_iff₀ (sq_pos_of_pos hQ)).mpr
        have hqδ : 1/r₀+1<p 2 := (le_max_right _ _).trans_lt hne.1
        have hqδ' : 1/r₀<(p 2)^2 := by nlinarith
        exact le_of_lt (by simpa [mul_comm] using (div_lt_iff₀ hr₀).mp hqδ')
      have hNorm := hsmall (show k∈Ioc 0 r₀ from ⟨hk,hkR⟩)
      change GammaPowerLayer.normalizer k≤(3/4)*k at hNorm
      have hWbd : (n:ℝ)*w≤W := by
        have H : ¬Rw<‖(n:ℝ)*(p 1/p 2)‖ := hwbad
        rw [← hew,Real.norm_eq_abs,abs_of_pos (mul_pos hnR hw)] at H
        dsimp [W]; linarith [le_of_not_gt H]
      have hkw : k=A*w := by dsimp [w]; field_simp
      have hsize : (n:ℝ)*k≤K := by
        rw [hkw]
        have h := mul_le_mul hAhi hWbd (mul_pos hnR hw).le (by positivity : 0≤2*a)
        apply le_trans _ (le_max_right 1 (2*a*W))
        nlinarith only [h]
      let C := -Threshold.sampleMin s n ω
      have hCeq : Threshold.sampleMin s n ω=UnivariateML.Endpoint.sampleMin hn d :=
        Threshold.sampleMin_eq_fin s hn ω
      have hCspec := UnivariateML.Endpoint.min_spec hn d
      have hCmax (i : Fin n) : y i≤C := by
        dsimp [y,C]; rw [hCeq]
        exact neg_le_neg (hCspec.1 i)
      have hContact : ∃ i,y i=C := by
        obtain ⟨i,hi⟩ := hCspec.2
        exact ⟨i,by dsimp [y,C]; rw [hCeq,hi]⟩
      have hCneg : C≤0 := by obtain ⟨i,hi⟩ := hContact; rw [← hi]; exact hy i
      have hCbd : -(n:ℝ)*C≤Rm := by
        have H : ‖(n:ℝ)*Threshold.sampleMin s n ω‖≤Rm := le_of_not_gt hmbad
        dsimp [C]
        rw [Real.norm_eq_abs] at H
        linarith [le_abs_self ((n:ℝ)*Threshold.sampleMin s n ω)]
      have hv := profile_location_bounds hn y hp hQ hpos hfit C hCmax hContact hK hNorm hsize
      change C-w*log K≤v ∧ v≤C at hv
      have hX : ‖X n ω‖≤Rm+W*log K := by
        change ‖(n:ℝ)*physicalEndpoint p‖≤_
        unfold physicalEndpoint
        rw [← hew]
        change ‖(n:ℝ)*v‖≤_
        rw [Real.norm_eq_abs,abs_of_nonpos (mul_nonpos_of_nonneg_of_nonpos hnR.le (hv.2.trans hCneg))]
        nlinarith [mul_le_mul_of_nonneg_left hv.1 hnR.le,mul_le_mul_of_nonneg_right hWbd hKlog]
      let A₀ := Threshold.exponentialShape s n ω
      have hA₀near : |A₀-a|<a/2 := by
        have H : ‖rootNError (Threshold.exponentialShape s) a n ω‖≤Ra := le_of_not_gt habad
        change ‖sqrt (n:ℝ) • (A₀-a)‖≤Ra at H
        rw [smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg hs.le] at H
        have H' := (div_lt_iff₀ ha).mp hnlarge
        change 2*Ra < sqrt (n:ℝ)*a at H'
        by_contra! h
        nlinarith only [H,H',mul_le_mul_of_nonneg_left h hs.le]
      have hA₀lo : a/2≤A₀ := by linarith [(abs_lt.mp hA₀near).1]
      have hA₀hi : A₀≤2*a := by linarith [(abs_lt.mp hA₀near).2]
      have hA₀pos : 0<A₀ := (half_pos ha).trans_le hA₀lo
      let T := ∑ i,(C-y i)
      have hTmean : Threshold.exponentialGapMean s n ω=T/(n:ℝ) := by
        unfold Threshold.exponentialGapMean empiricalMean
        rw [← Fin.sum_univ_eq_sum_range,smul_eq_mul,← div_eq_inv_mul]
        dsimp [T,C,y,d]
        simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,
          Finset.sum_neg_distrib]
        field_simp
        ring
      have hA₀Eq : A₀=(n:ℝ)/T := by unfold A₀ Threshold.exponentialShape; rw [hTmean,inv_div]
      have hTpos : 0<T := by
        rw [hA₀Eq] at hA₀pos
        exact (div_pos_iff.mp hA₀pos).resolve_right (fun h ↦ hnR.not_gt h.1) |>.2
      have hgap := profile_bulk_gap hn y hp hQ hpos hfit C hCmax hContact hTpos hK hNorm hsize
      change (n:ℝ)*(A/((n:ℝ)/T)-1-log (A/((n:ℝ)/T)))≤K*log K at hgap
      rw [← hA₀Eq] at hgap
      have hAbd := quadratic_gap_bound ha hApos hAhi hA₀lo hA₀hi hK hgap
      have hA₀bd : sqrt (n:ℝ)*|A₀-a|≤Ra := by
        have H : ‖rootNError (Threshold.exponentialShape s) a n ω‖≤Ra := le_of_not_gt habad
        change ‖sqrt (n:ℝ) • (A₀-a)‖≤Ra at H
        simpa [smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg hs.le] using H
      have hY : ‖Y n ω‖≤Ra+6*a*sqrt (K*log K) := by
        change ‖sqrt (n:ℝ) • (A-a)‖≤_
        rw [smul_eq_mul,Real.norm_eq_abs,abs_mul,abs_of_nonneg hs.le]
        have H := abs_add_le (A-A₀) (A₀-a)
        rw [show A-A₀+(A₀-a)=A-a by ring] at H
        nlinarith [mul_le_mul_of_nonneg_left H hs.le]
      have hmax := max_le (hX.trans (le_max_left _ _)) (hY.trans (le_max_right _ _))
      change R<‖max ‖X n ω‖ ‖Y n ω‖‖ at hω
      rw [Real.norm_eq_abs,abs_of_nonneg ((norm_nonneg (X n ω)).trans (le_max_left _ _))] at hω
      exact (not_lt_of_ge hmax) hω
    calc
      _≤P ((H n)ᶜ∪Bw∪Bm∪Ba) := measure_mono hsub
      _≤P ((H n)ᶜ∪Bw∪Bm)+P Ba := measure_union_le _ _
      _≤P ((H n)ᶜ∪Bw)+P Bm+P Ba := add_le_add (measure_union_le _ _) le_rfl
      _≤P (H n)ᶜ+P Bw+P Bm+P Ba := add_le_add (add_le_add (measure_union_le _ _) le_rfl) le_rfl
      _<η/4+η/4+η/4+η/4 := ENNReal.add_lt_add (ENNReal.add_lt_add (ENNReal.add_lt_add hHn hWn) hMn) hAn
      _=η := by
        rw [← ENNReal.add_div,← ENNReal.add_div,← ENNReal.add_div,
          show η+η+η+η=η*(4:ℝ≥0∞) by rw [show (4:ℝ≥0∞)=1+1+1+1 by norm_num]; simp [mul_add]]
        exact ENNReal.mul_div_cancel_right (by norm_num) (by norm_num)
  refine ⟨hWidth,?_ ,?_⟩
  · intro η hη
    obtain ⟨R,hR,h⟩ := hBoth η hη
    refine ⟨R,hR,?_⟩
    filter_upwards [h] with n hn
    apply (measure_mono ?_).trans_lt hn
    intro ω hw
    change R<‖X n ω‖ at hw
    change R<‖max ‖X n ω‖ ‖Y n ω‖‖
    rw [Real.norm_eq_abs,abs_of_nonneg ((norm_nonneg _).trans (le_max_left _ _))]
    exact hw.trans_le (le_max_left _ _)
  · intro η hη
    obtain ⟨R,hR,h⟩ := hBoth η hη
    refine ⟨R,hR,?_⟩
    filter_upwards [h] with n hn
    apply (measure_mono ?_).trans_lt hn
    intro ω hw
    change R<‖Y n ω‖ at hw
    change R<‖max ‖X n ω‖ ‖Y n ω‖‖
    rw [Real.norm_eq_abs,abs_of_nonneg ((norm_nonneg _).trans (le_max_left _ _))]
    exact hw.trans_le (le_max_right _ _)

end Asymptotics.GenGammaFreePowerRate
