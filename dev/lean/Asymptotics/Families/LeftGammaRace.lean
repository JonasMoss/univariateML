module
public import Asymptotics.Families.Twopiece4GedHeldArgmax
public import Asymptotics.Families.GenGammaFreePowerBulk
public import Asymptotics.Families.LeftGammaProfile
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftGammaRace
open Twopiece4GedProfilePath Twopiece4GedPathLaw Twopiece4UniformSoftmin
open Twopiece4ExponentialRace

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {a : ℝ}

noncomputable def marks (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) : Fin n→ℝ :=
  fun i ↦ (n:ℝ)*a*s.obs i w

theorem marks_measurable (s : IIDSample P (expMeasure a)) (n : ℕ) :
    AEMeasurable (marks s n) P := by
  apply AEMeasurable.of_eval
  intro i
  exact (s.law i).aemeasurable.const_mul _

theorem marks_law (ha : 0<a) (s : IIDSample P (expMeasure a)) {n : ℕ} (hn : 0<n) :
    P.map (marks s n)=product n (1/(n:ℝ)) := by
  let f (x : ℝ) := (n:ℝ)*a*x
  have hf : Measurable f := by unfold f; fun_prop
  have h : iIndepFun (fun i : Fin n ↦ fun w ↦ marks s n w i) P :=
    (s.independent.precomp (Fin.val_injective (n:=n))).comp (fun _ : Fin n ↦ f) (fun _ ↦ hf)
  have hl (i : Fin n) : P.map (fun w ↦ marks s n w i)=expMeasure (1/(n:ℝ)) := by
    change P.map (f ∘ s.obs i.val)=_
    rw [← AEMeasurable.map_map_of_aemeasurable hf.aemeasurable (s.law i).aemeasurable,
      (s.law i).map_eq]
    have hnR : 0<(n:ℝ) := by exact_mod_cast hn
    have H := TauCeti.Probability.expMeasure_map_const_mul (r:=a) (mul_pos hnR ha)
    convert H using 1
    field_simp [ha.ne',hnR.ne']
  rw [show P.map (marks s n)=Measure.pi (fun i : Fin n ↦ P.map (fun w ↦ marks s n w i)) from
    (iIndepFun_iff_map_fun_eq_pi_map (fun i : Fin n ↦ (hf.comp_aemeasurable (s.law i).aemeasurable))).1 h]
  simp_rw [hl,product]

noncomputable def samplePath (R : ℝ) (s : IIDSample P (expMeasure a)) (n : ℕ) (w : Ω) :=
  path R n (marks s n w)

/-- The profiled gamma criterion at fixed true bulk rate, on the
physical width scale n*a*w, is exactly the previously constructed
exponential-race path, including the sharp branch. -/
theorem sample_path_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (samplePath R s) atTop (poissonPath R hR) (fun _ ↦ P) law := by
  have h := tendstoInDistribution_of_ae_tendsto
    (fun n ↦ (racePath_measurable R n).aemeasurable)
    ((poissonPath_measurable R hR).comp headTail_measurable).aemeasurable (coupled_path_limit hR)
  refine ⟨fun n ↦ (path_measurable R n).comp_aemeasurable (marks_measurable s n),
    (poissonPath_measurable R hR).aemeasurable,?_⟩
  have hlim := h.tendsto
  have he : stdExpSpace.map (poissonPath R hR ∘ headTail)=law.map (poissonPath R hR) := by
    rw [← Measure.map_map (poissonPath_measurable R hR) headTail_measurable,headTail_law]
  have hlim' : (⟨stdExpSpace.map (poissonPath R hR ∘ headTail),inferInstance⟩ :
      ProbabilityMeasure C(↑(Icc (0:ℝ) R),ℝ))=⟨law.map (poissonPath R hR),inferInstance⟩ :=
    Subtype.ext he
  rw [hlim'] at hlim
  apply hlim.congr'
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply Subtype.ext
  change stdExpSpace.map (racePath R n)=P.map (samplePath R s n)
  rw [racePath_law R hn]
  change _=P.map (path R n ∘ marks s n)
  rw [← AEMeasurable.map_map_of_aemeasurable (path_measurable R n).aemeasurable (marks_measurable s n),
    marks_law ha s hn]

#print axioms sample_path_limit

/-- Profile in physical width ell=n*a*w and positive rate A=a*c.
Width zero includes the exact sharp endpoint trace. -/
noncomputable def localCriterion {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (c ell : ℝ) :=
  c*first hn x+gammaTerm n (c*ell)+c*ell*log (c*ell)-c*ell-c*ell*log (normalizedSum hn x ell)

theorem local_zero {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) (c : ℝ) :
    localCriterion hn x c 0=c*first hn x := by
  simp [localCriterion,gammaTerm,Gamma_one]

theorem local_eq {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {c ell : ℝ} (hc : 0<c) (hell : 0≤ell) :
    localCriterion hn x c ell=c*criterion hn x ell+
      gammaTerm n (c*ell)-c*gammaTerm n ell+c*ell*log c := by
  rcases hell.lt_or_eq with h|h
  · unfold localCriterion criterion
    rw [log_mul hc.ne' h.ne']
    ring
  · subst ell
    simp [localCriterion,criterion,gammaTerm,Gamma_one]

/-- The only discrepancy between the random-rate objective and a
positive multiple of the fixed-rate path is deterministic drift.
It converges uniformly as c→1 and n→∞. -/
theorem drift_uniform {R : ℝ} (hR : 0<R) {ε : ℝ} (hε : 0<ε) :
    ∃ δ>0,∀ᶠ n : ℕ in atTop,∀ c : ℝ, |c-1|<δ →
      ∀ ell∈Icc (0:ℝ) R,
      |gammaTerm n (c*ell)-c*gammaTerm n ell+c*ell*log c|<ε := by
  have hlog := (continuousAt_log (one_ne_zero : (1:ℝ)≠0)).eventually
    (Metric.ball_mem_nhds (log 1) (show 0<ε/(4*R) by positivity))
  obtain ⟨d,hd,hdB⟩ := Metric.mem_nhds_iff.mp hlog
  let δ := min d (1/2)
  have hδ : 0<δ := lt_min hd (by norm_num)
  obtain hN := LeftGammaProfile.uniform_normalizer (show 0<2*R by positivity)
    (show 0<ε/8 by positivity)
  refine ⟨δ,hδ,?_⟩
  filter_upwards [hN,eventually_gt_atTop (0:ℕ)] with n hn hnpos c hc ell hell
  have hcabs := abs_lt.mp (hc.trans_le (min_le_right d (1/2)))
  have hc0 : 0<c := by linarith [hcabs.1]
  have hc2 : c≤2 := by linarith [hcabs.2]
  have hcl : c*ell∈Icc 0 (2*R) := ⟨mul_nonneg hc0.le hell.1,
    mul_le_mul hc2 hell.2 hell.1 (by norm_num)⟩
  have hl : ell∈Icc 0 (2*R) := ⟨hell.1,by linarith [hell.2]⟩
  have hnorm (r : ℝ) (hr : r∈Icc 0 (2*R)) :
      |gammaTerm n r-r*eulerMascheroniConstant|<ε/8 := by
    have H := hn r hr 1
    convert H using 1
    unfold gammaTerm LeftGammaProfile.gain LeftGammaProfile.limitGain GammaPowerLayer.normalizer
    ring_nf
  have hlog' := hdB (show c∈Metric.ball (1:ℝ) d from by
    rw [Metric.mem_ball,Real.dist_eq]; exact hc.trans_le (min_le_left _ _))
  change dist (log c) (log 1)<ε/(4*R) at hlog'
  rw [Real.dist_eq,log_one,sub_zero] at hlog'
  have hb : |c*ell*log c|<ε/2 := by
    rw [abs_mul,abs_of_nonneg hcl.1]
    calc
      _ ≤ 2*R*|log c| := mul_le_mul_of_nonneg_right hcl.2 (abs_nonneg _)
      _ < 2*R*(ε/(4*R)) := mul_lt_mul_of_pos_left hlog' (by positivity)
      _ = ε/2 := by field_simp <;> norm_num
  have he : gammaTerm n (c*ell)-c*gammaTerm n ell+c*ell*log c =
      (gammaTerm n (c*ell)-c*ell*eulerMascheroniConstant)-
      c*(gammaTerm n ell-ell*eulerMascheroniConstant)+c*ell*log c := by ring
  rw [he]
  refine (abs_add_le _ _).trans_lt ?_
  have h1 := abs_sub (gammaTerm n (c*ell)-c*ell*eulerMascheroniConstant)
    (c*(gammaTerm n ell-ell*eulerMascheroniConstant))
  rw [abs_mul,abs_of_pos hc0] at h1
  have h2 := mul_lt_mul_of_pos_left (hnorm ell hl) hc0
  nlinarith [hnorm (c*ell) hcl,hb,mul_le_mul_of_nonneg_right hc2 (show 0≤ε/8 by positivity)]

#print axioms drift_uniform

noncomputable def rawMarks {n : ℕ} (a : ℝ) (d : Fin n→ℝ) := fun i ↦ (n:ℝ)*a*d i

noncomputable def profiled {n : ℕ} (hn : 0<n) (a : ℝ) (d : Fin n→ℝ) (q : ℝ×ℝ) :=
  (∑ i, (log q.1-q.1*d i))+localCriterion hn (rawMarks a d) (q.1/a) q.2

def profileDomain : Set (ℝ×ℝ) := Ioi 0 ×ˢ Ici 0

noncomputable def contact {n : ℕ} (hn : 0<n) (a : ℝ) (d : Fin n→ℝ) :=
  -(first hn (rawMarks a d))/((n:ℝ)*a)

theorem contact_upper {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ) (i : Fin n) :
    -d i≤contact hn a d := by
  have H := first_le hn (rawMarks a d) i
  have hnR : 0<(n:ℝ)*a := by positivity
  unfold contact
  apply (le_div_iff₀ hnR).mpr
  change first hn (rawMarks a d)≤(n:ℝ)*a*d i at H
  linarith

theorem profile_sharp {n : ℕ} (hn : 0<n) {a A : ℝ} (ha : 0<a) (d : Fin n→ℝ) :
    profiled hn a d (A,0)=∑ i,(log A+A*(-d i-contact hn a d)) := by
  unfold profiled
  rw [local_zero]
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  simp only [contact,Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,
    Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  field_simp [ha.ne',hnR]
  simp only [Finset.sum_neg_distrib]
  ring

noncomputable def finiteParam {n : ℕ} (hn : 0<n) (a : ℝ) (d : Fin n→ℝ) (q : ℝ×ℝ) :=
  let k := q.1/a*q.2/(n:ℝ)
  let b := (n:ℝ)*a/q.2
  GenGammaFreePowerRate.fromKernel k q.1
    (GammaPowerLayer.profileEndpoint (fun i ↦ -d i) (contact hn a d) b k)

theorem finiteParam_domain {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) (hwidth : 0<q.2) :
    finiteParam hn a d q∈GenGamma.domain ∧ 0<(finiteParam hn a d q) 2 := by
  have hA : 0<q.1 := hq.1
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hk : 0<q.1/a*q.2/(n:ℝ) := by positivity
  exact ⟨GenGammaFreePowerRate.fromKernel_domain hk hA,by
    change 0<1/sqrt (q.1/a*q.2/(n:ℝ)); positivity⟩

theorem profile_layerSum {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {ell : ℝ} (he : 0<ell) :
    GammaPowerLayer.layerSum (fun i ↦ -d i) (contact hn a d) ((n:ℝ)*a/ell)=
      normalizedSum hn (rawMarks a d) ell := by
  unfold GammaPowerLayer.layerSum normalizedSum
  apply Finset.sum_congr rfl
  intro i _
  congr 1
  unfold contact rawMarks
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  field_simp [ha.ne',hnR,he.ne']
  ring

/-- Exact equality of the profile with the genuine generalized gamma
likelihood, after optimizing its physical endpoint. -/
theorem profiled_finite {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) (hwidth : 0<q.2) :
    profiled hn a d q=∑ i,GenGamma.logDensity (-d i) (finiteParam hn a d q) := by
  have hA : 0<q.1 := hq.1
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let k := q.1/a*q.2/(n:ℝ)
  let b := (n:ℝ)*a/q.2
  have hk : 0<k := by dsimp [k]; positivity
  have hb : 0<b := by dsimp [b]; positivity
  have hkb : k*b=q.1 := by dsimp [k,b]; field_simp
  have hb' : q.1/k=b := by dsimp [k,b]; field_simp
  change profiled hn a d q=∑ i,GenGamma.logDensity (-d i)
    (GenGammaFreePowerRate.fromKernel k q.1 (GammaPowerLayer.profileEndpoint (fun i ↦ -d i) (contact hn a d) b k))
  simp_rw [GenGammaFreePowerRate.fromKernel_logDensity hk hA,hb']
  have H := GammaPowerLayer.profile_value hn (fun i ↦ -d i) (contact hn a d) hb hk
  dsimp only at H
  rw [hkb,show GammaPowerLayer.layerSum (fun i ↦ -d i) (contact hn a d) b =
      normalizedSum hn (rawMarks a d) q.2 from profile_layerSum hn ha d hwidth] at H
  have hnk : (n:ℝ)*k=q.1/a*q.2 := by dsimp [k]; field_simp
  rw [hnk] at H
  have hsum : 0<normalizedSum hn (rawMarks a d) q.2 :=
    zero_lt_one.trans_le (normalizedSum_bounds hn _ hwidth.le).1
  rw [log_div hsum.ne' (mul_pos (div_pos hA ha) hwidth).ne'] at H
  have hsharp := profile_sharp hn (A:=q.1) ha d
  unfold profiled at hsharp ⊢
  rw [local_zero] at hsharp
  unfold localCriterion gammaTerm GammaPowerLayer.normalizer at *
  dsimp [k] at H
  linarith

#print axioms profiled_finite

theorem finiteParam_coordinates {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) (he : 0<q.2) :
    let p := finiteParam hn a d q
    1/(p 1*p 2)=q.1 ∧ 1/(p 2)^2=q.1/a*q.2/(n:ℝ) := by
  intro p
  let k := q.1/a*q.2/(n:ℝ)
  have hk : 0<k := by dsimp [k]; have hA : 0<q.1 := hq.1; positivity
  have hA : 0<q.1 := hq.1
  change 1/(sqrt k/q.1*(1/sqrt k))=q.1 ∧ 1/(1/sqrt k)^2=k
  constructor
  · field_simp [(sqrt_pos.mpr hk).ne',hA.ne']
  · rw [div_pow,sq_sqrt hk.le,one_pow,one_div_div,div_one]

/-- Every positive-Q parameter is dominated by the closed profile
at its own rate and physical width. -/
theorem profile_dominates {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {p : GenGamma.Parameter} (hp : p∈GenGamma.domain) (hQ : 0<p 2) :
    let q := (1/(p 1*p 2),(n:ℝ)*a*(p 1/p 2))
    q∈profileDomain ∧
    (∑ i,GenGamma.logDensity (-d i) p)≤profiled hn a d q := by
  intro q
  have hσ : 0<p 1 := hp
  let k := 1/(p 2)^2
  let A := 1/(p 1*p 2)
  let v := p 0-k/A*log k
  have hk : 0<k := by dsimp [k]; positivity
  have hA : 0<A := by dsimp [A]; positivity
  have he : 0<q.2 := by dsimp [q]; positivity
  have hq : q∈profileDomain := ⟨hA,he.le⟩
  refine ⟨hq,?_⟩
  rw [profiled_finite hn ha d hq he]
  have hke : q.1/a*q.2/(n:ℝ)=k := by
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    dsimp [q,k]
    field_simp [ha.ne',hnR,hσ.ne',hQ.ne']
  have hbe : (n:ℝ)*a/q.2=A/k := by
    have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
    dsimp [q,k,A]
    field_simp [ha.ne',hnR,hσ.ne',hQ.ne']
  simp_rw [GenGammaFreePowerRate.toKernel hp hQ]
  unfold finiteParam
  simp only [hke,hbe]
  change (∑ i, GammaPowerLayer.kernel k (A/k) v (-d i))≤
    ∑ i,GenGamma.logDensity (-d i) (GenGammaFreePowerRate.fromKernel k A
      (GammaPowerLayer.profileEndpoint (fun i ↦ -d i) (contact hn a d) (A/k) k))
  simp_rw [GenGammaFreePowerRate.fromKernel_logDensity hk hA]
  exact GammaPowerLayer.kernel_profile hn _ _ (div_pos hA hk) hk v

theorem profiled_competitive {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a)
    (d : Fin n→ℝ) (hd : ∀ i,0≤d i) {q : ℝ×ℝ}
    (hfit : IsMaxOn (profiled hn a d) profileDomain q) :
    (∑ i,(log a-a*d i))≤profiled hn a d q := by
  have h := hfit (show (a,0)∈profileDomain from ⟨ha,le_rfl⟩)
  change profiled hn a d (a,0)≤profiled hn a d q at h
  rw [profile_sharp hn ha] at h
  apply le_trans _ h
  apply Finset.sum_le_sum
  intro i _
  have hc : contact hn a d≤0 := by
    unfold contact
    apply div_nonpos_of_nonpos_of_nonneg _ (by positivity)
    obtain ⟨j,hj⟩ := first_witness hn (rawMarks a d)
    rw [hj]
    exact neg_nonpos.mpr (mul_nonneg (by positivity) (hd j))
  nlinarith [mul_nonpos_of_nonneg_of_nonpos ha.le hc]

/-- At any maximizing positive width the exact profiled log-gain
must be nonnegative relative to the sharp trace at the same rate. -/
theorem profile_gain_nonneg {n : ℕ} (hn : 0<n) {a : ℝ}
    (d : Fin n→ℝ) {q : ℝ×ℝ} (hq : q∈profileDomain)
    (hfit : IsMaxOn (profiled hn a d) profileDomain q) :
    0≤gammaTerm n (q.1/a*q.2)+q.1/a*q.2*log (q.1/a*q.2)-q.1/a*q.2-
      q.1/a*q.2*log (normalizedSum hn (rawMarks a d) q.2) := by
  have h := hfit (show (q.1,0)∈profileDomain from ⟨hq.1,le_rfl⟩)
  change profiled hn a d (q.1,0)≤profiled hn a d q at h
  unfold profiled at h
  rw [local_zero] at h
  unfold localCriterion at h
  linarith

/-- The sharp-branch rate equation needs only maximality over the sharp
trace. -/
theorem sharp_rate_eq_of {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {A : ℝ} (hA : 0<A) (hfit : ∀ b>0, profiled hn a d (b,0)≤profiled hn a d (A,0)) :
    A⁻¹=(∑ i,d i)/(n:ℝ)+contact hn a d := by
  let f (b : ℝ) := ∑ i, (log b+b*(-d i-contact hn a d))
  have hmax : IsMaxOn f (Ioi 0) A := by
    intro b hb
    have h := hfit b hb
    change profiled hn a d (b,0)≤profiled hn a d (A,0) at h
    change f b≤f A
    simpa only [profile_sharp hn ha,f] using h
  have hd (i : Fin n) : HasDerivAt (fun b ↦ log b+b*(-d i-contact hn a d))
      (A⁻¹+(-d i-contact hn a d)) A := by
    exact (by convert (hasDerivAt_log hA.ne').add ((hasDerivAt_id A).mul_const (-d i-contact hn a d)) using 1 <;> first | rfl | simp)
  have H := (hmax.isLocalMax (Ioi_mem_nhds hA)).hasDerivAt_eq_zero
    (HasDerivAt.fun_sum (u:=Finset.univ) (fun i _ ↦ hd i))
  simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,Finset.sum_neg_distrib] at H
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  apply (mul_left_cancel₀ hnR)
  rw [mul_add,show (n:ℝ)*((∑ i,d i)/(n:ℝ))=∑ i,d i by field_simp [hnR]]
  linarith

theorem sharp_rate_eq {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {A : ℝ} (hA : 0<A) (hfit : IsMaxOn (profiled hn a d) profileDomain (A,0)) :
    A⁻¹=(∑ i,d i)/(n:ℝ)+contact hn a d :=
  sharp_rate_eq_of hn ha d hA fun b hb ↦ hfit (show (b,0)∈profileDomain from ⟨hb,le_rfl⟩)

#print axioms profile_dominates
#print axioms profile_gain_nonneg
#print axioms sharp_rate_eq

theorem fit_finite_max {n : ℕ} (hn : 0<n) {a : ℝ} (ha : 0<a) (d : Fin n→ℝ)
    {q : ℝ×ℝ} (hq : q∈profileDomain) (he : 0<q.2)
    (hfit : IsMaxOn (profiled hn a d) profileDomain q) :
    IsMaxOn (fun p ↦ ∑ i,GenGamma.logDensity (-d i) p)
      {p∈GenGamma.domain | 0<p 2} (finiteParam hn a d q) := by
  intro p hp
  have h := profile_dominates hn ha d hp.1 hp.2
  have H := hfit h.1
  change (∑ i,GenGamma.logDensity (-d i) p)≤
    ∑ i,GenGamma.logDensity (-d i) (finiteParam hn a d q)
  rw [← profiled_finite hn ha d hq he]
  exact h.2.trans H

theorem contact_sample {n : ℕ} (hn : 0<n) (ha : 0<a)
    (s : IIDSample P (expMeasure a)) (w : Ω) :
    contact hn a (fun i : Fin n ↦ s.obs i w) = -Threshold.sampleMin s n w := by
  rw [Threshold.sampleMin_eq_fin s hn]
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  obtain ⟨j,hj⟩ := first_witness hn d
  have hmin i := first_le hn d i
  have heq : first hn d=UnivariateML.Endpoint.sampleMin hn d := by
    letI : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
    unfold UnivariateML.Endpoint.sampleMin
    obtain ⟨i,hi,he⟩ := Finset.mem_image.mp (Finset.min'_mem (Finset.univ.image d) (Finset.univ_nonempty.image d))
    rw [← he]
    apply first_eq
    intro l
    rw [he]
    exact Finset.min'_le _ _ (Finset.mem_image.mpr ⟨l,Finset.mem_univ _,rfl⟩)
  have hM : first hn (rawMarks a d)=rawMarks a d j := by
    apply first_eq
    intro i
    unfold rawMarks
    exact mul_le_mul_of_nonneg_left (by rw [← hj]; exact hmin i) (by positivity)
  change contact hn a d = -UnivariateML.Endpoint.sampleMin hn d
  rw [← heq,contact,hM,hj]
  unfold rawMarks
  have hnR : (n:ℝ)≠0 := by exact_mod_cast hn.ne'
  field_simp [ha.ne',hnR]

theorem sharp_rate_sample_of {n : ℕ} (hn : 0<n) (ha : 0<a)
    (s : IIDSample P (expMeasure a)) (w : Ω) {A : ℝ} (hA : 0<A)
    (hfit : ∀ b>0, profiled hn a (fun i : Fin n ↦ s.obs i w) (b,0)≤
      profiled hn a (fun i : Fin n ↦ s.obs i w) (A,0)) :
    A=Threshold.exponentialShape s n w := by
  have h := sharp_rate_eq_of hn ha _ hA hfit
  rw [contact_sample hn ha s w] at h
  unfold Threshold.exponentialShape Threshold.exponentialGapMean empiricalMean
  simp only [id_eq,smul_eq_mul]
  have he : (∑ i : Fin n,s.obs i w)/(n:ℝ) + -Threshold.sampleMin s n w =
      (n:ℝ)⁻¹ * ∑ i∈Finset.range n,s.obs i w - Threshold.sampleMin s n w := by
    rw [Fin.sum_univ_eq_sum_range (f:=fun i : ℕ ↦ s.obs i w)]
    ring
  rw [he] at h
  rw [← h,inv_inv]

theorem sharp_rate_sample {n : ℕ} (hn : 0<n) (ha : 0<a)
    (s : IIDSample P (expMeasure a)) (w : Ω) {A : ℝ} (hA : 0<A)
    (hfit : IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) profileDomain (A,0)) :
    A=Threshold.exponentialShape s n w :=
  sharp_rate_sample_of hn ha s w hA fun b hb ↦ hfit (show (b,0)∈profileDomain from ⟨hb,le_rfl⟩)

def fitEvent (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : Prop :=
  ∀ hn : 0<n, m.estimate n w∈profileDomain ∧
    IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i w)) profileDomain (m.estimate n w)

/-- A single probabilistic collar applies to every positive-width
maximizer of the closed profile, regardless of whether the sharp
branch wins on other samples. -/
theorem positive_collar (ha : 0<a) (s : IIDSample P (expMeasure a)) {e r : ℝ}
    (he : 0<e) (hr : 0<r) :
    ∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω (hn : 0<n),ω∈G n → ∀ q∈profileDomain,0<q.2 →
        IsMaxOn (profiled hn a (fun i : Fin n ↦ s.obs i ω)) profileDomain q →
        |q.1-a|<e ∧ q.1/a*q.2/(n:ℝ)≤r := by
  let R := max 2 (1/r+1)
  have hR : 0<R := (by norm_num : (0:ℝ)<2).trans_le (le_max_left _ _)
  obtain ⟨G,hG,hb⟩ := GenGammaFreePowerConfine.free_competitors_near ha s e R he hR
  obtain ⟨H,hH,ho⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  refine ⟨fun n ↦ G n∩H n,GenGammaFreePowerConfine.failure_inter hG hH,?_⟩
  intro n w hn hw q hq he' hfit
  let d : Fin n→ℝ := fun i ↦ s.obs i w
  let p := finiteParam hn a d q
  have hp := finiteParam_domain hn ha d hq he'
  have hval := profiled_competitive hn ha d (fun i ↦ (ho n w hw.2).1 i |>.le) hfit
  rw [profiled_finite hn ha d hq he'] at hval
  have H' := hb n w hn hw.1 p hp.1 hval
  have hco := finiteParam_coordinates hn ha d hq he'
  refine ⟨?_,?_⟩
  · simpa only [← hco.1] using H'.2.2
  · rw [← hco.2]
    have hP : 0<p 2 := hp.2
    have h1 : 1/r+1<p 2 := (le_max_right _ _).trans_lt H'.1
    have h2 : 1/r<(p 2)^2 := by
      have h3 : 0<1/r := one_div_pos.mpr hr
      have h4 : 1<p 2 := by linarith
      nlinarith [mul_pos (sub_pos.mpr h4) hP]
    apply (div_le_iff₀ (sq_pos_of_pos hP)).mpr
    have H'' := (div_lt_iff₀ hr).mp h2
    nlinarith

theorem width_tight (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    BoundedInProbability P (fun n w ↦ (m.estimate n w).2) := by
  obtain ⟨r₀,hr₀,hsmall⟩ := mem_nhdsGT_iff_exists_Ioc_subset.mp TrGammaHeldLayerRate.normalizer_small
  change 0<r₀ at hr₀
  let r := min r₀ (1/40)
  have hr : 0<r := lt_min hr₀ (by norm_num)
  obtain ⟨G,hG,hb⟩ := positive_collar ha s (e:=a/100) (r:=r) (by positivity) hr
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have hR : Tendsto (fun M : ℝ ↦ ENNReal.ofReal (8400/(a*M))) atTop (𝓝 0) := by
    have ht : Tendsto (fun M : ℝ ↦ 8400/(a*M)) atTop (𝓝 0) := by
      refine (show Tendsto (fun M : ℝ ↦ 8400/a*M⁻¹) atTop (𝓝 0) from by
        simpa using tendsto_inv_atTop_zero.const_mul (8400/a)).congr (fun M ↦ by ring)
    simpa [Function.comp_def] using ENNReal.continuous_ofReal.continuousAt.tendsto.comp ht
  obtain ⟨M,hM0,hM⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (hR.eventually (Iio_mem_nhds hη2))).exists
  obtain ⟨J,hJ,hobs⟩ := GenGammaFreePowerConfine.mean_event ha s (e:=1) one_pos
  let H (n : ℕ) := (G n∩{w | fitEvent s m n w})∩J n
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) :=
    GenGammaFreePowerConfine.failure_inter (GenGammaFreePowerConfine.failure_inter hG (show Tendsto (fun n ↦ P {w | fitEvent s m n w}ᶜ) atTop (𝓝 0) from hm)) hJ
  refine ⟨a*M,by positivity,?_⟩
  filter_upwards [eventually_gt_atTop (0:ℕ),hH.eventually (Iio_mem_nhds hη2)] with n hn hHn
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  let Bad : Set Ω := {ω | ∃ w : ℝ,M/(n:ℝ)≤w ∧ a*w≤1/20 ∧
    PowerLayerWidthBounds.layerSum s n w ω<(5/6)*(n:ℝ)*a*w}
  have hsub : {ω | a*M<‖(m.estimate n ω).2‖}⊆(H n)ᶜ∪Bad := by
    intro ω hω
    by_cases hw : ω∈H n
    · right
      let q := m.estimate n ω
      have hq := (hw.1.2 hn).1
      have hf := (hw.1.2 hn).2
      have hA : 0<q.1 := hq.1
      have hE : 0≤q.2 := hq.2
      have hbig : a*M<q.2 := by simpa [q,Real.norm_eq_abs,abs_of_nonneg hE] using hω
      have he : 0<q.2 := (mul_pos ha hM0).trans hbig
      have hnear := hb n ω hn hw.1.1 q hq he hf
      let k := q.1/a*q.2/(n:ℝ)
      let w := q.2/((n:ℝ)*a)
      have hk : 0<k := by dsimp [k]; positivity
      have hw0 : 0<w := by dsimp [w]; positivity
      have hkw : k=q.1*w := by dsimp [k,w]; field_simp
      have hAlo : a/2≤q.1 := by linarith [(abs_lt.mp hnear.1).1]
      have hAhi : q.1≤101*a/100 := by linarith [(abs_lt.mp hnear.1).2]
      have hkmax : k≤1/40 := hnear.2.trans (min_le_right _ _)
      have hwmax : a*w≤1/20 := by
        rw [hkw] at hkmax
        nlinarith [mul_le_mul_of_nonneg_right hAlo hw0.le]
      have hwbig : M/(n:ℝ)≤w := by
        unfold w
        apply (le_div_iff₀ (mul_pos hnR ha)).mpr
        field_simp [hnR.ne']
        nlinarith only [hbig,mul_pos hnR ha]
      refine ⟨w,hwbig,hwmax,?_⟩
      have hNorm := hsmall (show k∈Ioc 0 r₀ from ⟨hk,hnear.2.trans (min_le_left _ _)⟩)
      change GammaPowerLayer.normalizer k≤(3/4)*k at hNorm
      let d : Fin n→ℝ := fun i ↦ s.obs i ω
      let Z := normalizedSum hn (rawMarks a d) q.2
      have hZ : 0<Z := zero_lt_one.trans_le (normalizedSum_bounds hn _ he.le).1
      have hnk : 0<(n:ℝ)*k := mul_pos hnR hk
      have heq : (n:ℝ)*k=q.1/a*q.2 := by dsimp [k]; field_simp
      have hgain := profile_gain_nonneg hn d hq hf
      rw [← heq] at hgain
      change 0≤gammaTerm n ((n:ℝ)*k)+(n:ℝ)*k*log ((n:ℝ)*k)-(n:ℝ)*k-
        (n:ℝ)*k*log Z at hgain
      have hgamma : gammaTerm n ((n:ℝ)*k)=(n:ℝ)*GammaPowerLayer.normalizer k := by
        unfold gammaTerm GammaPowerLayer.normalizer
        rw [show (n:ℝ)*k/(n:ℝ)=k by field_simp]
        ring
      rw [hgamma] at hgain
      have hratio : log ((n:ℝ)*k/Z)≥1/4 := by
        rw [log_div hnk.ne' hZ.ne']
        have H := mul_le_mul_of_nonneg_left hNorm hnR.le
        by_contra! h
        have h' := mul_lt_mul_of_pos_left h hnk
        nlinarith only [H,hgain,h']
      have hratio' : (5/4)*Z≤(n:ℝ)*k := by
        have h := log_le_sub_one_of_pos (div_pos hnk hZ)
        have H : (5/4:ℝ)≤(n:ℝ)*k/Z := by linarith
        exact (le_div_iff₀ hZ).mp H
      -- The observations are nonnegative on an event of full law; for
      -- this comparison the contact must be nonnegative in distance.
      have hZlow : PowerLayerWidthBounds.layerSum s n w ω≤Z := by
        unfold Z PowerLayerWidthBounds.layerSum normalizedSum PowerLayerWidthBounds.mark
        rw [← Fin.sum_univ_eq_sum_range]
        apply Finset.sum_le_sum
        intro i _
        apply exp_le_exp.mpr
        have hfirst : 0≤first hn (rawMarks a d) := by
          obtain ⟨j,hj⟩ := first_witness hn (rawMarks a d)
          rw [hj]
          unfold rawMarks d
          exact mul_nonneg (mul_pos hnR ha).le ((hobs n ω hw.2).1 j).le
        have heq' : -s.obs i ω/w= -(rawMarks a d i)/q.2 := by
          unfold w rawMarks d
          field_simp [ha.ne',hnR.ne',he.ne']
        rw [heq']
        exact (div_le_div_iff_of_pos_right he).mpr (by linarith)
      rw [hkw] at hratio'
      by_contra! hbad
      have H := mul_le_mul_of_nonneg_right hAhi (mul_pos hnR hw0).le
      nlinarith only [hratio',hZlow,hbad,H,mul_pos (mul_pos hnR ha) hw0]
    · exact Or.inl hw
  calc
    _≤P ((H n)ᶜ∪Bad) := measure_mono hsub
    _≤P (H n)ᶜ+P Bad := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add hHn
      ((PowerLayerWidthBounds.uniform_lower_failure ha hM0 s hn).trans_lt hM)
    _=η := ENNReal.add_halves _

theorem sharp_consistent (ha : 0<a) (s : IIDSample P (expMeasure a)) :
    TendstoInMeasure P (Threshold.exponentialShape s) atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  refine tendsto_order.2 ⟨fun b hb ↦ Eventually.of_forall fun _ ↦ hb.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨r,_,hr⟩ := boundedInProbability_of_limit (Threshold.exponential_shape_limit ha s) η hη
  have hs : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hr,hs.eventually (eventually_gt_atTop (r/ε))] with n hn hsn
  refine (measure_mono (t:={w | r<‖rootNError (Threshold.exponentialShape s) a n w‖}) ?_).trans_lt hn
  intro w hw
  change ε≤‖Threshold.exponentialShape s n w-a‖ at hw
  change r<‖rootNError (Threshold.exponentialShape s) a n w‖
  rw [rootNError,norm_smul,Real.norm_of_nonneg (sqrt_nonneg _)]
  exact ((div_lt_iff₀ hε).mp hsn).trans_le (mul_le_mul_of_nonneg_left hw (sqrt_nonneg _))

theorem rate_consistent (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1) atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨G,hG,hb⟩ := positive_collar ha s (e:=ε) (r:=1) hε one_pos
  have hsharp := (tendstoInMeasure_iff_norm.mp (sharp_consistent ha s)) ε hε
  let F (n : ℕ) := {w | fitEvent s m n w}
  let H (n : ℕ) := {w | ε≤‖Threshold.exponentialShape s n w-a‖}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  have hH : Tendsto (fun n ↦ P (H n)) atTop (𝓝 0) := hsharp
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (show Tendsto (fun n ↦ P (G n)ᶜ+P (F n)ᶜ+P (H n)) atTop (𝓝 0) by simpa using (hG.add hF).add hH)
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  refine (measure_mono (t:=((G n)ᶜ∪(F n)ᶜ)∪H n) ?_).trans
    ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  intro w hw
  by_contra! hh
  have hg : w∈G n := by by_contra h; exact hh (Or.inl (Or.inl h))
  have hf : w∈F n := by by_contra h; exact hh (Or.inl (Or.inr h))
  let q := m.estimate n w
  have hq := (hf hn).1
  have hfit := (hf hn).2
  have hA : 0<q.1 := hq.1
  rcases lt_or_eq_of_le hq.2 with he|he
  · exact (not_lt_of_ge (by simpa [q,Real.norm_eq_abs] using hw))
      (hb n w hn hg q hq he hfit).1
  · have heq : q=(q.1,0) := Prod.ext rfl he.symm
    have hrate := sharp_rate_sample hn ha s w hA (heq ▸ hfit)
    apply hh (Or.inr ?_)
    change ε≤‖Threshold.exponentialShape s n w-a‖
    rw [← hrate]
    exact hw

#print axioms width_tight
#print axioms rate_consistent

omit [IsProbabilityMeasure P] in
theorem ratio_of_rate (ha : 0<a) {m : EstimatorSequence Ω (ℝ×ℝ)}
    (hm : TendstoInMeasure P (fun n w ↦ (m.estimate n w).1) atTop (fun _ ↦ a)) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1/a) atTop (fun _ ↦ 1) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have H := (tendstoInMeasure_iff_norm.mp hm) (ε*a) (mul_pos hε ha)
  apply H.congr' ?_
  apply Eventually.of_forall
  intro n
  apply congrArg P
  ext w
  simp only [mem_setOf_eq,Real.norm_eq_abs]
  rw [show (m.estimate n w).1/a-1=((m.estimate n w).1-a)/a by field_simp [ha.ne'],abs_div,abs_of_pos ha]
  exact (le_div_iff₀ ha).symm

theorem ratio_consistent (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n w ↦ (m.estimate n w).1/a) atTop (fun _ ↦ 1) :=
  ratio_of_rate ha (rate_consistent ha s m hm)

omit [IsProbabilityMeasure P] in
theorem domain_of_fit {s : IIDSample P (expMeasure a)} {m : EstimatorSequence Ω (ℝ×ℝ)}
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {w | m.estimate n w∉profileDomain}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn using measure_mono fun w hw hf ↦ hw (hf hn).1

noncomputable def driftPath (R : ℝ) (n : ℕ) (c : ℝ) : C(Icc (0:ℝ) R,ℝ) := by
  by_cases hc : 0<c
  · refine ⟨fun t ↦ gammaTerm n (c*t)-c*gammaTerm n t+c*t*log c,?_⟩
    have h : ContinuousOn (fun t : ℝ ↦ gammaTerm n (c*t)) (Icc (0:ℝ) R) :=
      (gammaTerm_continuousOn n (R:=c*R)).comp (continuous_const.mul continuous_id).continuousOn
        (fun t ht ↦ ⟨mul_nonneg hc.le ht.1,mul_le_mul_of_nonneg_left ht.2 hc.le⟩)
    exact ((h.sub ((gammaTerm_continuousOn n).const_mul c)).add
      ((continuous_const.mul continuous_id).mul continuous_const).continuousOn).domRestrict
  · exact 0

theorem driftPath_apply (R : ℝ) (n : ℕ) {c : ℝ} (hc : 0<c) (t : Icc (0:ℝ) R) :
    driftPath R n c t=gammaTerm n (c*t)-c*gammaTerm n t+c*t*log c := by
  simp [driftPath,hc]
  rfl

theorem driftPath_measurable (R : ℝ) (n : ℕ) : Measurable (driftPath R n) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro t
  have hG : Measurable (gammaTerm n) := by
    unfold gammaTerm
    exact (measurable_const.mul (Real.measurable_log.comp
      (Real.measurable_Gamma.comp (by fun_prop))))
  have h : (fun c ↦ driftPath R n c t)=fun c ↦ if 0<c then
      gammaTerm n (c*t)-c*gammaTerm n t+c*t*log c else 0 := by
    funext c
    by_cases hc : 0<c <;> simp [driftPath,hc]
    <;> rfl
  rw [h]
  exact Measurable.ite (measurableSet_lt measurable_const measurable_id)
    (((hG.comp (by fun_prop)).sub (measurable_id.mul_const _)).add
      ((measurable_id.mul_const _).mul measurable_log)) measurable_const

noncomputable def fittedPath (R : ℝ) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : C(Icc (0:ℝ) R,ℝ) :=
  ((m.estimate n w).1/a) • samplePath R s n w+driftPath R n ((m.estimate n w).1/a)

theorem fittedPath_eval (R : ℝ) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) {n : ℕ} (hn : 0<n) (w : Ω)
    (hc : 0<(m.estimate n w).1/a) (t : Icc (0:ℝ) R) :
    fittedPath R s m n w t=localCriterion hn (marks s n w) ((m.estimate n w).1/a) t := by
  unfold fittedPath samplePath
  rw [ContinuousMap.add_apply,ContinuousMap.smul_apply,smul_eq_mul,path_eval hn,driftPath_apply _ _ hc,
    local_eq hn _ hc t.property.1]
  ring

omit [IsProbabilityMeasure P] in
theorem drift_vanishes {c : ℕ→Ω→ℝ} (hc : TendstoInMeasure P c atTop (fun _ ↦ 1))
    {R : ℝ} (hR : 0<R) :
    TendstoInMeasure P (fun n w ↦ driftPath R n (c n w)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  obtain ⟨δ,hδ,hb⟩ := drift_uniform hR (half_pos hε)
  let e := min δ (1/2)
  have he : 0<e := lt_min hδ (by norm_num)
  have hprob := (tendstoInMeasure_iff_norm.mp hc) e he
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hprob
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [hb] with n hn
  apply measure_mono
  intro w hw
  by_contra! hh
  have hpos : 0<c n w := by
    have H := abs_lt.mp ((show |c n w-1|<e by simpa [Real.norm_eq_abs] using hh).trans_le
      (min_le_right δ (1/2)))
    linarith [H.1]
  have hnorm : ‖driftPath R n (c n w)‖≤ε/2 := by
    rw [ContinuousMap.norm_le _ (half_pos hε).le]
    intro t
    rw [driftPath_apply _ _ hpos,Real.norm_eq_abs]
    exact (hn _ ((show |c n w-1|<e by simpa [Real.norm_eq_abs] using hh).trans_le
      (min_le_left _ _)) _ t.property).le
  have H : ε≤‖driftPath R n (c n w)‖ := by
    change ε≤‖driftPath R n (c n w)-0‖ at hw
    simpa using hw
  linarith

theorem fitted_path_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hm : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    {R : ℝ} (hR : 0<R) :
    TendstoInDistribution (fittedPath R s m) atTop (poissonPath R hR) (fun _ ↦ P) law := by
  have hM (n : ℕ) : AEMeasurable (fun w ↦ (m.estimate n w).1/a) P :=
    ((m.measurable_estimate n).fst.div_const _).aemeasurable
  have hF := sample_path_limit ha s hR
  have hC := hF.continuous_comp_prodMk_of_tendstoInMeasure_const
    (g:=fun q : C(Icc (0:ℝ) R,ℝ)×ℝ ↦ q.2 • q.1)
    (continuous_snd.smul continuous_fst) (ratio_consistent ha s m hm) hM
  have hD := hC.add_of_tendstoInMeasure_const (drift_vanishes (ratio_consistent ha s m hm) hR)
    (fun n ↦ (driftPath_measurable R n).comp_aemeasurable (hM n))
  exact hD.congr (fun n ↦ ae_of_all _ fun w ↦ rfl) (ae_of_all _ fun z ↦ by simp)

#print axioms fitted_path_limit


open Twopiece4GedGlobalPoisson
open Twopiece4GedHeldArgmax (encode encode_continuous decode decode_measurable decode_continuousAt encode_abs decode_encode augment augment_continuous augment_max augment_unique)


theorem fittedPath_aemeasurable (R : ℝ) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) : AEMeasurable (fittedPath R s m n) P := by
  have hM : AEMeasurable (fun w ↦ (m.estimate n w).1/a) P :=
    ((m.measurable_estimate n).fst.div_const _).aemeasurable
  exact (hM.smul ((path_measurable R n).comp_aemeasurable (marks_measurable s n))).add
    ((driftPath_measurable R n).comp_aemeasurable hM)

noncomputable def windowShape (R : ℝ) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (n : ℕ) (w : Ω) : ↑(Icc (0:ℝ) R) := by
  classical
  exact if h : (m.estimate n w).2∈Icc (0:ℝ) R then ⟨(m.estimate n w).2,h⟩
    else selector R hR (fittedPath R s m n w)

theorem windowShape_measurable (R : ℝ) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    AEMeasurable (windowShape R hR s m n) P := by
  classical
  have h : AEMeasurable (fun w ↦ (windowShape R hR s m n w:ℝ)) P := by
    let A := (fun w ↦ (m.estimate n w).2) ⁻¹' Icc (0:ℝ) R
    have hA : MeasurableSet A := (m.measurable_estimate n).snd measurableSet_Icc
    rw [show (fun w ↦ (windowShape R hR s m n w:ℝ))=
        A.piecewise (fun w ↦ (m.estimate n w).2) (fun w ↦ (selector R hR (fittedPath R s m n w):ℝ)) by
      ext w; by_cases hw : (m.estimate n w).2∈Icc (0:ℝ) R <;> simp [windowShape,hw,A,piecewise]]
    exact ((m.measurable_estimate n).snd.aestronglyMeasurable.restrict.piecewise hA.nullMeasurableSet
      (measurable_subtype_coe.comp_aemeasurable ((selector_measurable R hR).comp_aemeasurable
        (fittedPath_aemeasurable R s m n))).aestronglyMeasurable.restrict).aemeasurable

  exact h.subtype_mk


theorem windowShape_max (ha : 0<a) (R : ℝ) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ))
    {n : ℕ} (hn : 0<n) (w : Ω) (hf : fitEvent s m n w) :
    IsMaxOn (fittedPath R s m n w) univ (windowShape R hR s m n w) := by
  classical
  by_cases hw : (m.estimate n w).2∈Icc (0:ℝ) R
  · rw [windowShape,dite_eq_left hw]
    intro t _
    change fittedPath R s m n w t≤fittedPath R s m n w ⟨(m.estimate n w).2,hw⟩
    have hA : 0<(m.estimate n w).1 := (hf hn).1.1
    have hc : 0<(m.estimate n w).1/a := div_pos hA ha
    rw [fittedPath_eval R s m hn w hc,fittedPath_eval R s m hn w hc]
    have H := (hf hn).2 (show ((m.estimate n w).1,(t:ℝ))∈profileDomain from ⟨hA,t.property.1⟩)
    change profiled hn a (fun i : Fin n ↦ s.obs i w) ((m.estimate n w).1,(t:ℝ))≤
      profiled hn a (fun i : Fin n ↦ s.obs i w) (m.estimate n w) at H
    unfold profiled at H
    exact le_of_add_le_add_left H
  · rw [windowShape,dite_eq_right hw]
    exact selector_max R hR _

section CompactMark
variable {R : ℝ}
local notation "T" => Icc (0:ℝ) R
local notation "J" => Icc (-1:ℝ) 1
noncomputable def windowFitTuple (R : ℝ) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ))
    (n : ℕ) (w : Ω) :=
  ((windowShape R hR s m n w:ℝ),
    (eulerMascheroniConstant-1)*(windowShape R hR s m n w:ℝ)-
      (fittedPath R s m n w) (windowShape R hR s m n w))

theorem windowFitTuple_measurable (R : ℝ) (hR : 0<R)
    (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) :
    AEMeasurable (windowFitTuple R hR s m n) P := by
  have ha := windowShape_measurable R hR s m n
  have hf := fittedPath_aemeasurable R s m n
  have hv := measurable_subtype_coe.comp_aemeasurable ha
  exact hv.prodMk ((aemeasurable_const.mul hv).sub
    (continuous_eval.measurable.comp_aemeasurable (hf.prodMk ha)))

/-- The compact argmax theorem applied once to the marked criterion;
its second coordinate recovers the attained unprofiled width. -/
theorem windowFitTuple_limit (ha0 : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0))
    (hR : 0<R) :
    TendstoInDistribution (windowFitTuple R hR s m) atTop (windowStat R) (fun _ ↦ P) law := by
  let F := fittedPath R s m
  let G := poissonPath R hR
  let a := windowShape R hR s m
  let b (z : Z) := selector R hR (G z)
  let A (n : ℕ) (w : Ω) : T×J := (a n w,encode (F n w (a n w)))
  let B (z : Z) : T×J := (b z,encode (G z (b z)))
  have hF := fitted_path_limit ha0 s m hfit hR
  have ha n := windowShape_measurable R hR s m n
  have hb : Measurable b := (selector_measurable R hR).comp (poissonPath_measurable R hR)
  have hA (n : ℕ) : AEMeasurable (A n) P := (ha n).prodMk
    (encode_continuous.measurable.comp_aemeasurable
      (continuous_eval.measurable.comp_aemeasurable ((hF.forall_aemeasurable n).prodMk (ha n))))
  have hB : AEMeasurable B law := (hb.prodMk (encode_continuous.measurable.comp
    (continuous_eval.measurable.comp ((poissonPath_measurable R hR).prodMk hb)))).aemeasurable
  have hmax : Tendsto (fun n ↦ P {w | ¬IsMaxOn (augment (F n w)) univ (A n w)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfit
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact measure_mono (fun w hw hf ↦ hw (augment_max (F n w) (a n w) (windowShape_max ha0 R hR s m hn w hf)))
  have hu : ∀ᵐ z ∂law,∀ t : T×J,IsMaxOn (augment (G z)) univ t→t=B z := by
    filter_upwards [poissonPath_unique R hR] with z hz t ht
    exact augment_unique (G z) (b z) (selector_max R hR _) (fun u hu ↦ hz u _ hu (selector_max R hR _)) t ht
  have h := RateupArgmax.compact_argmax_limit _ _ A B hA hB
    (hF.continuous_comp augment_continuous) hmax hu
  let D (q : T×J) := ((q.1:ℝ),(eulerMascheroniConstant-1)*(q.1:ℝ)-decode q.2)
  have hD : Measurable D := measurable_subtype_coe.comp measurable_fst |>.prodMk
    ((measurable_const.mul (measurable_subtype_coe.comp measurable_fst)).sub
      (decode_measurable.comp (measurable_subtype_coe.comp measurable_snd)))
  have hcont : ∀ᵐ z ∂law,ContinuousAt D (B z) := by
    apply ae_of_all
    intro z
    have h1 : Continuous (fun q : T×J ↦ (q.1:ℝ)) := continuous_subtype_val.comp continuous_fst
    have h2 : Continuous (fun q : T×J ↦ (q.2:ℝ)) := continuous_subtype_val.comp continuous_snd
    have hd : ContinuousAt (fun q : T×J ↦ decode q.2) (B z) :=
      (decode_continuousAt (encode_abs (G z (b z)))).comp' (f:=fun q : T×J ↦ (q.2:ℝ)) (x:=B z) h2.continuousAt
    exact h1.continuousAt.prodMk ((h1.continuousAt.const_mul _).sub hd)
  apply (h.comp_of_ae_continuousAt_eval hD hcont).congr
  · intro n
    apply ae_of_all
    intro w
    simp [D,A,windowFitTuple,decode_encode,F,a]
  · apply ae_of_all
    intro z
    simp [D,B,b,G,windowStat,hR,windowTuple,decode_encode]


end CompactMark

/-- The attained criterion yields the scaled physical log endpoint
after the first-order drift correction; this definition includes width zero. -/
noncomputable def fittedTuple (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) (w : Ω) : ℝ×ℝ := by
  classical
  exact if hn : 0<n then
    let q := m.estimate n w
    (q.2,(eulerMascheroniConstant-1)*q.2-localCriterion hn (marks s n w) (q.1/a) q.2)
    else (0,0)

theorem fittedTuple_measurable (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ)) (n : ℕ) : AEMeasurable (fittedTuple s m n) P := by
  by_cases hn : 0<n
  · rw [show fittedTuple s m n=fun w ↦ ((m.estimate n w).2,(eulerMascheroniConstant-1)*(m.estimate n w).2-localCriterion hn (marks s n w) ((m.estimate n w).1/a) (m.estimate n w).2) by funext w; simp [fittedTuple,hn]]
    have hm : AEMeasurable (marks s n) P := marks_measurable s n
    have hc : AEMeasurable (fun w ↦ (m.estimate n w).1/a) P :=
      ((m.measurable_estimate n).fst.div_const _).aemeasurable
    have he : AEMeasurable (fun w ↦ (m.estimate n w).2) P :=
      (m.measurable_estimate n).snd.aemeasurable
    have hF : AEMeasurable (fun w ↦ first hn (marks s n w)) P :=
      (first_continuous hn).measurable.comp_aemeasurable hm
    have hS : AEMeasurable (fun w ↦ normalizedSum hn (marks s n w) (m.estimate n w).2) P := by
      unfold normalizedSum
      exact Finset.aemeasurable_fun_sum _ fun i _ ↦
        ((hF.sub ((measurable_pi_apply i).comp_aemeasurable hm)).div he).exp
    have hG : Measurable (gammaTerm n) := by
      unfold gammaTerm
      exact measurable_const.mul (Real.measurable_log.comp (Real.measurable_Gamma.comp (by fun_prop)))
    unfold localCriterion
    exact he.prodMk ((he.const_mul _).sub ((((hc.mul hF).add
      (hG.comp_aemeasurable (hc.mul he))).add ((hc.mul he).mul (hc.mul he).log)).sub (hc.mul he) |>.sub ((hc.mul he).mul hS.log)))
  · rw [show fittedTuple s m n=fun _ ↦ (0,0) by funext w; simp [fittedTuple,hn]]
    exact aemeasurable_const

theorem fittedTuple_limit (ha : 0<a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ×ℝ))
    (hfit : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    TendstoInDistribution (fittedTuple s m) atTop globalTuple (fun _ ↦ P) law := by
  let Y (R : ℝ) (n : ℕ) (w : Ω) : ℝ×ℝ := by
    classical
    exact if hR : 0<R then windowFitTuple R hR s m n w else (0,0)
  let Q (R : ℝ) : ProbabilityMeasure (ℝ×ℝ) :=
    ⟨law.map (windowStat R),(Measure.isProbabilityMeasure_map_iff (windowStat_measurable R).aemeasurable).2 inferInstance⟩
  let L : ProbabilityMeasure (ℝ×ℝ) :=
    ⟨law.map globalTuple,(Measure.isProbabilityMeasure_map_iff globalTuple_aemeasurable).2 inferInstance⟩
  have hY (R : ℝ) (hR : 0<R) : TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure (ℝ×ℝ)) := by
    have h := windowFitTuple_limit ha s m hfit hR
    have hEq : Y R=windowFitTuple R hR s m := by funext n w; simp [Y,hR]
    rw [hEq]
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    simp only [Measure.map_id,Q,ProbabilityMeasure.coe_mk]
    exact h.tendsto
  have hQL : Tendsto Q atTop (𝓝 L) := windowStat_limit.tendsto
  have happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | fittedTuple s m n w≠Y R n w}≤ENNReal.ofReal ε := by
    intro ε hε
    let η := ENNReal.ofReal ε/2
    have hη : 0<η := ENNReal.div_pos (ENNReal.ofReal_pos.mpr hε).ne' (by norm_num)
    obtain ⟨B,hB,hprob⟩ := width_tight ha s m hfit η hη
    filter_upwards [eventually_gt_atTop B] with R hR
    have hRp : 0<R := hB.trans_lt hR
    filter_upwards [eventually_gt_atTop (0:ℕ),hprob,hfit.eventually (Iio_mem_nhds hη)] with n hn htail hnF
    let F := {w | ¬fitEvent s m n w}
    let A := {w | B<‖(m.estimate n w).2‖}
    have hsub : {w | fittedTuple s m n w≠Y R n w}⊆A∪F := by
      intro w hw
      by_contra! hbad
      have hfitw : fitEvent s m n w := not_not.mp (fun h ↦ hbad (Or.inr h))
      have ht := (hfitw hn).1
      have hR' : (m.estimate n w).2≤R := by
        have hh : ‖(m.estimate n w).2‖≤B := le_of_not_gt fun h ↦ hbad (Or.inl h)
        rw [Real.norm_eq_abs,abs_of_nonneg ht.2] at hh
        exact hh.trans hR.le
      have he : (m.estimate n w).2∈Icc (0:ℝ) R := ⟨ht.2,hR'⟩
      apply hw
      simp only [fittedTuple,hn,dite_eq_left,Y,hRp,windowFitTuple,windowShape,he,Subtype.coe_mk]
      rw [fittedPath_eval R s m hn w (div_pos ht.1 ha) ⟨(m.estimate n w).2,he⟩]
    have hh : P (A∪F)<η+η := (measure_union_le _ _).trans_lt (ENNReal.add_lt_add htail hnF)
    have he : η+η=ENNReal.ofReal ε := by rw [← two_mul,ENNReal.mul_div_cancel (by norm_num) (by norm_num)]
    exact (measure_mono hsub).trans (hh.le.trans_eq he)
  have h := RateupMarkedArgmax.window_transfer (fittedTuple s m) (fittedTuple_measurable s m)
    Y Q L hY hQL happrox
  refine ⟨h.forall_aemeasurable,globalTuple_aemeasurable,?_⟩
  simpa only [Measure.map_id,L,ProbabilityMeasure.coe_mk] using h.tendsto


#print axioms fittedTuple_limit
end Asymptotics.LeftGammaRace
