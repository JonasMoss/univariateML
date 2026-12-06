module

public import Asymptotics.Families.Disc2HyperPoissonModel
public import Asymptotics.Families.Disc2HyperPoissonPoly
import all UnivariateML.Family.Discrete4Hyper
import all Asymptotics.Families.Disc2BNBinomPoissonZero
import all Asymptotics.Families.Disc2HyperPoissonModel
import all Asymptotics.Families.HypergeometricCells
import Mathlib.Tactic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal unitInterval
namespace Asymptotics.Disc2HyperPoissonBounds
open Disc2HyperPoissonModel
open Disc2BNBinomPoissonZero (cellPoly zeroPoly stepPoly)
open UnivariateML.Hypergeometric (mass Compatible)
open HypergeometricCells (law_mass mass_pos_iff)

noncomputable def Mbin (d : ℕ) (p : I) := (d:ℝ)*(p:ℝ)/(1-(p:ℝ))

/-- Transfer finite urn expansions to the binomial closure by the
existence-library escape, before taking any statistical limit. -/
theorem binomial_approx {d k : ℕ} (hd : 0<d) (hk : k≤d) (p : I)
    (hp : (p:ℝ)∈Ioo 0 1) :
    ∃ K N : ℕ→ℕ,
      (∀ᶠ t in atTop,0<K t ∧ K t+d≤N t ∧ k≤K t) ∧
      Tendsto (fun t ↦ (K t:ℝ)*d/((N t:ℝ)-K t-d+1)) atTop (𝓝 (Mbin d p)) ∧
      Tendsto (fun t ↦ (K t:ℝ)⁻¹+(d:ℝ)⁻¹) atTop (𝓝 ((d:ℝ)⁻¹)) ∧
      Tendsto (fun t ↦ (K t:ℝ)⁻¹*(d:ℝ)⁻¹) atTop (𝓝 0) ∧
      Tendsto (fun t ↦ log (mass (K t) (N t) d k)) atTop
        (𝓝 (log ((binomial d p).real {k}))) := by
  have hp' : (p:ℝ)∈Icc 0 1 := ⟨hp.1.le,hp.2.le⟩
  obtain ⟨K,N,hN,hcompat,hfrac,hL⟩ :=
    UnivariateML.Discrete4Hyper.held_draw_reaches_binomial_face (fun i : Fin 1 ↦ k) d (fun _ ↦ hk) hp'
  have hNreal : Tendsto (fun t ↦ (N t:ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hN
  have hinv := tendsto_inv_atTop_zero.comp hNreal
  have hKinv : Tendsto (fun t ↦ (K t:ℝ)⁻¹) atTop (𝓝 0) := by
    have H := hinv.div hfrac hp.1.ne'
    rw [zero_div] at H
    apply H.congr'
    filter_upwards [hN.eventually (eventually_ge_atTop 1)] with t ht
    have hN0 : (N t:ℝ)≠0 := by exact_mod_cast (show N t≠0 by omega)
    change (N t:ℝ)⁻¹/((K t:ℝ)/N t)=(K t:ℝ)⁻¹
    by_cases hk : (K t:ℝ)=0
    · simp [hk]
    · field_simp [hk,hN0]
  have hKlarge : ∀ᶠ t in atTop, max k 1≤K t := by
    filter_upwards [hfrac.eventually (Ioi_mem_nhds (show (p:ℝ)/2<(p:ℝ) by linarith [hp.1])),
      hNreal.eventually (eventually_gt_atTop (2*(max k 1:ℕ)/((p:ℝ))))] with t ht ht'
    have hN0 : 0<(N t:ℝ) := (by positivity [hp.1] : (0:ℝ)≤2*(max k 1:ℕ)/(p:ℝ)).trans_lt ht'
    have h := (lt_div_iff₀ hN0).mp ht
    have H := (div_lt_iff₀ hp.1).mp ht'
    exact_mod_cast (show ((max k 1:ℕ):ℝ)≤K t by linarith)
  have hgap : ∀ᶠ t in atTop,K t+d≤N t := by
    filter_upwards [hfrac.eventually (Iio_mem_nhds (show (p:ℝ)<(1+p)/2 by linarith [hp.2])),
      hNreal.eventually (eventually_gt_atTop (2*(d:ℝ)/(1-(p:ℝ))))] with t ht ht'
    have hN0 : 0<(N t:ℝ) := (by positivity [sub_pos.mpr hp.2] : (0:ℝ)≤2*(d:ℝ)/(1-(p:ℝ))).trans_lt ht'
    have h := (div_lt_iff₀ hN0).mp ht
    have H := (div_lt_iff₀ (sub_pos.mpr hp.2)).mp ht'
    exact_mod_cast (show (K t:ℝ)+d≤N t by linarith)
  refine ⟨K,N,?_,?_,?_,?_,?_⟩
  · filter_upwards [hKlarge,hgap] with t h₁ h₂
    exact ⟨by omega,h₂,by omega⟩
  · have H := (hfrac.const_mul (d:ℝ)).div
      (((tendsto_const_nhds (x:=(1:ℝ))).sub hfrac).add (hinv.const_mul (1-(d:ℝ)))) (by linarith [hp.2] : 1-(p:ℝ)+(1-(d:ℝ))*0≠0)
    have H' : Tendsto (fun t ↦ (d:ℝ)*((K t:ℝ)/N t)/(1-(K t:ℝ)/N t+(1-(d:ℝ))*(N t:ℝ)⁻¹))
        atTop (𝓝 (Mbin d p)) := by
          convert H using 1
          · funext t; simp [Pi.div_apply,Function.comp_def,mul_comm]
          · simp [Mbin,mul_comm]
    refine H'.congr' ?_
    filter_upwards [hN.eventually (eventually_ge_atTop 1),hgap] with t ht hg
    have hN0 : (N t:ℝ)≠0 := by exact_mod_cast (show N t≠0 by omega)
    have hg' : (K t:ℝ)+d≤N t := by exact_mod_cast hg
    have hA : 0<(N t:ℝ)-K t-d+1 := by linarith
    have he : 1-(K t:ℝ)/N t+(1-(d:ℝ))*(N t:ℝ)⁻¹=((N t:ℝ)-K t-d+1)/N t := by field_simp; ring
    rw [he]
    field_simp [hA.ne',hN0] <;> ring
  · simpa using hKinv.add (tendsto_const_nhds (x:=(d:ℝ)⁻¹) (f:=atTop))
  · simpa using hKinv.mul_const ((d:ℝ)⁻¹)
  · have hl : Tendsto (fun t ↦ mass (K t) (N t) d k) atTop (𝓝 ((binomial d p).real {k})) := by
      simpa [UnivariateML.Hypergeometric.likelihood,UnivariateML.Discrete4Hyper.binomialFace,binomial_real_singleton] using hL
    have hpos : 0<(binomial d p).real {k} := by
      rw [binomial_real_singleton]
      have hch : (0:ℝ)<d.choose k := by exact_mod_cast Nat.choose_pos hk
      positivity [hp.1,sub_pos.mpr hp.2]
    exact hl.log hpos.ne'

noncomputable def env (B D : ℝ) (k : ℕ) :=
  D+(k:ℝ)^4*(12+(B+1)^3)/3+(k:ℝ)^3*(B+1)^2/2

theorem env_integrable (μ B D : ℝ) : Integrable (env B D) (poissonMeasure μ.toNNReal) := by
  have H := Face.NBinom.poly_integrable μ.toNNReal ((12+(B+1)^3)/3) ((B+1)^2/2) 0 0 D
  convert H using 1
  ext k; unfold env; ring

theorem represented_bounds {B : ℝ} (hB : 0<B) :
    ∃ D : ℝ,0≤D ∧ ∀ z Q,Represents z Q → good Q →
      z.1≤B → z.2.1+z.2.2≤1/2 → ∀ k : ℕ,0<(Q:Measure ℕ).real {k} →
      let c := z.2.1+z.2.2
      let e := log ((Q:Measure ℕ).real {k})-cellPoly z.1 (-c) (z.2.1*z.2.2) k
      e≤env B D k*c^3 ∧ ((k:ℝ)*c≤1/4 → |e|≤env B D k*c^3) := by
  obtain ⟨D₁,hD₁,H₁⟩ := Disc2HyperPoissonZero.cell_upper (show 0<B+1 by positivity)
  obtain ⟨D₂,hD₂,H₂⟩ := Disc2HyperPoissonZero.cell_expansion (show 0<B+1 by positivity)
  let D := D₁+D₂
  have hD : 0≤D := add_nonneg hD₁ hD₂
  have hupper (k : ℕ) : D₁+(k:ℝ)^3*(B+1)^2/2≤env B D k := by unfold env D; linarith [show 0≤(k:ℝ)^4*(12+(B+1)^3)/3 by positivity]
  have hlower (k : ℕ) : D₂+((k:ℝ)^4*(12+(B+1)^3)/3+(k:ℝ)^3*(B+1)^2/2)≤env B D k := by unfold env D; linarith
  refine ⟨D,hD,?_⟩
  intro z Q hr hg hm hc k hk c e
  rcases hr with ⟨μ,rfl,rfl⟩|⟨d,p,rfl,hQ⟩|⟨N,K,d,rfl,rfl⟩
  · have hμ := (good_chart (Or.inl ⟨μ,rfl,rfl⟩) hg).1
    have he : e=0 := by
      unfold e c truth cellPoly zeroPoly stepPoly
      change log ((poissonMeasure μ).real {k})-_=0
      rw [poissonMeasure_real_singleton]
      simp only [zero_add,neg_zero,mul_zero,zero_mul,zero_pow (by decide : (2:ℕ)≠0),
        sub_zero,add_zero,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul,
        Disc2HyperPoissonPoly.factorial_log]
      rw [log_div (by positivity) (by positivity),log_mul (by positivity) (by positivity),log_pow,log_exp]
      ring
    simp [he,c]
  · change (Q:Measure ℕ)=binomial d p at hQ
    have hgood : ∀ j≤2,0<(binomial d p).real {j} := by simpa [good,hQ] using hg
    obtain ⟨hd,hp⟩ := binomial_cells p hgood
    have hk' : k≤d := by
      by_contra! H
      rw [hQ,binomial_real_singleton,Nat.choose_eq_zero_of_lt H] at hk
      simp at hk
    obtain ⟨K,N,hgap,hM,hc',hw,hlog⟩ := binomial_approx (by omega : 0<d) hk' p hp
    let M t := (K t:ℝ)*d/((N t:ℝ)-K t-d+1)
    let C t := (K t:ℝ)⁻¹+(d:ℝ)⁻¹
    let W t := (K t:ℝ)⁻¹*(d:ℝ)⁻¹
    have hM0 : 0<Mbin d p := by unfold Mbin; positivity [hp.1,sub_pos.mpr hp.2]
    have hpoly : Tendsto (fun t ↦ cellPoly (M t) (-C t) (W t) k) atTop
        (𝓝 (cellPoly (Mbin d p) (-(d:ℝ)⁻¹) 0 k)) := by
      have H : ContinuousAt (fun q : ℝ×ℝ×ℝ ↦ cellPoly q.1 (-q.2.1) q.2.2 k) (Mbin d p,(d:ℝ)⁻¹,0) := by
        unfold cellPoly zeroPoly stepPoly
        fun_prop (disch := exact hM0.ne')
      exact H.tendsto.comp (hM.prodMk_nhds (hc'.prodMk_nhds hw))
    have he : Tendsto (fun t ↦ log (mass (K t) (N t) d k)-cellPoly (M t) (-C t) (W t) k)
        atTop (𝓝 e) := by
      unfold e c
      rw [hQ]
      simpa [Mbin] using hlog.sub hpoly
    have hbound : Tendsto (fun t ↦ env B D k*(C t)^3) atTop (𝓝 (env B D k*c^3)) := by
      simpa [c] using (hc'.pow 3).const_mul (env B D k)
    have hMb : Mbin d p < B+1 := by unfold Mbin; linarith
    have hc1 : (d:ℝ)⁻¹<1 := by change (d:ℝ)⁻¹+0≤1/2 at hc; linarith
    have hwindow : ∀ᶠ t in atTop,M t≤B+1 ∧ C t≤1 := by
      filter_upwards [hM.eventually (Iio_mem_nhds hMb),hc'.eventually (Iio_mem_nhds hc1)] with t h₁ h₂
      exact ⟨h₁.le,h₂.le⟩
    refine ⟨le_of_tendsto_of_tendsto he hbound ?_,?_⟩
    · filter_upwards [hwindow,hgap] with t ht hg
      exact (H₁ (K t) (N t) d hg.1 (by omega) hg.2.1 ht.1 ht.2 k hg.2.2 hk').trans
        (mul_le_mul_of_nonneg_right (hupper k) (by positivity))
    · intro hcollar
      have hcoll : (k:ℝ)*(d:ℝ)⁻¹<1/2 := by change (k:ℝ)*((d:ℝ)⁻¹+0)≤1/4 at hcollar; linarith
      apply le_of_tendsto_of_tendsto he.abs hbound
      filter_upwards [hwindow,hgap,(hc'.const_mul (k:ℝ)).eventually (Iio_mem_nhds hcoll)] with t ht hg hl
      exact (H₂ (K t) (N t) d hg.1 (by omega) hg.2.1 ht.1 ht.2 k hg.2.2 hk' hl.le).trans
        (mul_le_mul_of_nonneg_right (hlower k) (by positivity))
  · simp_rw [law_mass] at hk
    simp_rw [good,law_mass] at hg
    have H0 := (mass_pos_iff _ _ _ _).mp (hg 0 (by omega))
    have Hk := (mass_pos_iff _ _ _ _).mp hk
    have H2 := (mass_pos_iff _ _ _ _).mp (hg 2 le_rfl)
    unfold Compatible at H0 Hk H2
    have hc0 : 0≤c := by unfold c; positivity
    have hgap : K.val+d.val≤N := by omega
    have hM : (K:ℝ)*d/((N:ℝ)-K-d+1)≤B+1 := by linarith
    have hC : c≤1 := by linarith
    simp_rw [e,law_mass]
    refine ⟨(H₁ K.val N d.val (by omega) (by omega) hgap hM hC k (by omega) (by omega)).trans
      (mul_le_mul_of_nonneg_right (hupper k) (pow_nonneg hc0 3)),?_⟩
    intro hcoll
    exact (H₂ K.val N d.val (by omega) (by omega) hgap hM hC k (by omega) (by omega) (by linarith)).trans
      (mul_le_mul_of_nonneg_right (hlower k) (pow_nonneg hc0 3))

#print axioms represented_bounds
end Asymptotics.Disc2HyperPoissonBounds
end
