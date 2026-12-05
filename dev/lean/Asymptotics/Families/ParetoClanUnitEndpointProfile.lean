module

public import Asymptotics.Families.ParetoClanUnitRoot

set_option linter.style.header false
@[expose] public section
open Set Filter Topology Real
namespace Asymptotics.ParetoClanUnitEndpointProfile
local notation "V" => GB2.Parameter

noncomputable def profDensity (p : V) (d : ℝ) :=
  ParetoClanEdge.coefficient (p 3) (p 0) (p 1) (p 2) * d^(p 1*p 0-1) /
    (1+(p 3)^(-(p 0))*d^(p 0))^(p 1+p 2)

theorem profile_eq {p : V} (hp : p∈GB2.domain) {μ x : ℝ} (hx : μ<x) :
    ParetoClanMoving.density μ (p 3) (p 0) (p 1) (p 2) x = profDensity p (x-μ) :=
  ParetoClanEdge.positive_gap_formula hp.2.2.2 hx

theorem profile_continuous {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    ContinuousOn (profDensity p) (Ici 0) := by
  have hα : 0≤p 1*p 0-1 := by linarith
  have hγ : 0≤p 0 := hp.1.le
  have H1 : Continuous (fun d : ℝ ↦ d^(p 1*p 0-1)) := continuous_id.rpow_const fun _ ↦ Or.inr hα
  have H2 : Continuous (fun d : ℝ ↦ d^(p 0)) := continuous_id.rpow_const fun _ ↦ Or.inr hγ
  have H : Continuous (fun d : ℝ ↦ (1+(p 3)^(-(p 0))*d^(p 0))^(p 1+p 2)) :=
    (continuous_const.add (H2.const_mul ((p 3)^(-(p 0))))).rpow_const
      (fun _ ↦ Or.inr (by linarith [hp.2.1,hp.2.2.1]))
  unfold profDensity
  exact (continuous_const.mul H1).continuousOn.div H.continuousOn (fun d hd ↦ by
    have hd' : 0≤d := hd
    exact (Real.rpow_pos_of_pos (by positivity [hp.2.2.2]) _).ne')

theorem profile_zero {p : V} (hp : p∈GB2.domain) (ha : 1<p 0*p 1) :
    profDensity p 0=0 := by
  unfold profDensity
  rw [Real.zero_rpow (show p 1*p 0-1≠0 by linarith),mul_zero,zero_div]

theorem profile_pos {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    0<profDensity p d := by
  unfold profDensity ParetoClanEdge.coefficient
  exact div_pos (mul_pos (exp_pos _) (Real.rpow_pos_of_pos hd _))
    (Real.rpow_pos_of_pos (by positivity [hp.2.2.2]) _)

/-- For a feasible positive fixed gap, the likelihood is continuous in
all four nuisance coordinates, including at the unit exponent. -/
theorem profile_parameter_continuous {p : V} (hp : p∈GB2.domain) {d : ℝ} (hd : 0<d) :
    ContinuousAt (fun q : V ↦ profDensity q d) p := by
  have h := GB2.hasFDerivAt_logDensity hp (log d)
  have he : (fun q : V ↦ profDensity q d)=ᶠ[𝓝 p]
      (fun q ↦ exp (GB2.logDensity (log d) q-log d)) := by
    filter_upwards [GB2.isOpen_domain.mem_nhds hp] with q hq
    have H := profile_eq hq (μ:=0) hd
    rw [sub_zero,ParetoClanMoving.density,ite_eq_left hd,sub_zero] at H
    exact H.symm
  exact (show ContinuousAt (fun q ↦ exp (GB2.logDensity (log d) q-log d)) p from
    Real.continuous_exp.continuousAt.comp (h.continuousAt.sub continuousAt_const)).congr_of_eventuallyEq he

/-- The held-nuisance endpoint profile acquires an interior maximum
arbitrarily close to contact on the superunit side of any unit truth.
This is a finite-sample result: it does not assert a joint nuisance root. -/
theorem endpoint_local_max_near_unit {p : V} (hp : p∈GB2.domain) (ha : p 0*p 1=1)
    {n : ℕ} (hn : 0<n) (x : Fin n→ℝ) {m : ℝ} (hm : ∀ i,m≤x i)
    (hj : ∃ j,x j=m) {ε : ℝ} (hε : 0<ε) :
    ∀ᶠ q in 𝓝 p, q∈GB2.domain → 1<q 0*q 1 →
      ∃ t∈Ioo (0:ℝ) ε,
        IsLocalMax (fun u ↦ ∏ i, ParetoClanMoving.density (m-u) (q 3) (q 0) (q 1) (q 2) (x i)) t := by
  let L (q : V) (t : ℝ) := ∏ i, profDensity q (x i-m+t)
  have hmid : L p ε < L p (ε/2) := by
    have H := ParetoClanEdge.likelihood_strictMono hn hp.2.2.2 hp.1 hp.2.1 hp.2.2.1
      (show p 1*p 0≤1 by linarith) x hm
    have h := H (show m-ε∈Iio m by change m-ε<m; linarith)
      (show m-ε/2∈Iio m by change m-ε/2<m; linarith) (by linarith)
    have he (t : ℝ) (ht : 0<t) :
        (∏ i, ParetoClanMoving.density (m-t) (p 3) (p 0) (p 1) (p 2) (x i))=L p t := by
      apply Finset.prod_congr rfl
      intro i _
      rw [profile_eq hp (show m-t<x i by linarith [hm i]),show x i-(m-t)=x i-m+t by ring]
    change (∏ i, ParetoClanMoving.density (m-ε) (p 3) (p 0) (p 1) (p 2) (x i)) <
      ∏ i, ParetoClanMoving.density (m-ε/2) (p 3) (p 0) (p 1) (p 2) (x i) at h
    rwa [he ε hε,he (ε/2) (half_pos hε)] at h
  have hcont (t : ℝ) (ht : 0<t) : ContinuousAt (fun q ↦ L q t) p := by
    apply tendsto_finsetProd Finset.univ
    intro i _
    exact profile_parameter_continuous hp (by linarith [hm i])
  have H := ((hcont (ε/2) (half_pos hε)).sub (hcont ε hε)).tendsto.eventually
    (Ioi_mem_nhds (sub_pos.mpr hmid))
  filter_upwards [H] with q hq hD hSuper
  have hcontq : ContinuousOn (L q) (Icc 0 ε) := by
    apply continuousOn_finsetProd
    intro i _
    exact (profile_continuous hD hSuper).comp
      ((continuous_const.add continuous_id).continuousOn) (fun t ht ↦ by
        change 0≤x i-m+t
        linarith [hm i,ht.1])
  obtain ⟨t,ht,hM⟩ := isCompact_Icc.exists_isMaxOn (nonempty_Icc.mpr hε.le) hcontq
  have hmidpos : 0<L q (ε/2) := Finset.prod_pos (fun i _ ↦ profile_pos hD (by linarith [hm i]))
  have hzero : L q 0=0 := by
    obtain ⟨j,hj⟩ := hj
    apply Finset.prod_eq_zero (Finset.mem_univ j)
    rw [hj,sub_self,add_zero,profile_zero hD hSuper]
  have ht0 : 0<t := by
    by_contra! h
    have he : t=0 := le_antisymm h ht.1
    have hh := hM (show ε/2∈Icc 0 ε from ⟨by linarith,by linarith⟩)
    change L q (ε/2)≤L q t at hh
    rw [he,hzero] at hh
    exact hmidpos.not_ge hh
  have htε : t<ε := by
    by_contra! h
    have he : t=ε := le_antisymm ht.2 h
    have hh := hM (show ε/2∈Icc 0 ε from ⟨by linarith,by linarith⟩)
    change L q (ε/2)≤L q t at hh
    rw [he] at hh
    have hq' : 0<L q (ε/2)-L q ε := hq
    linarith
  refine ⟨t,⟨ht0,htε⟩,?_⟩
  have hlocal := hM.isLocalMaxOn.isLocalMax (Icc_mem_nhds ht0 htε)
  have he : (fun u ↦ ∏ i, ParetoClanMoving.density (m-u) (q 3) (q 0) (q 1) (q 2) (x i))=ᶠ[𝓝 t] L q := by
    filter_upwards [Ioi_mem_nhds ht0] with u hu
    apply Finset.prod_congr rfl
    intro i _
    rw [profile_eq hD (show m-u<x i by linarith [hm i,show 0<u from hu]),
      show x i-(m-u)=x i-m+u by ring]
  exact hlocal.congr he.symm

end Asymptotics.ParetoClanUnitEndpointProfile
