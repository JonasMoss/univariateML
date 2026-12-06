module

public import Asymptotics.Families.WeibullClanFaceExclusion

set_option linter.style.header false
public section

open Set Filter Topology Real

namespace Asymptotics.WeibullClan

/-- A strict upper bound on the threshold trace gives a finite large-shape
neighborhood with the same upper bound, uniformly over *both* nuisance
parameters. The block may be arbitrary nonconstant log data. -/
theorem pgw_large_shape_neighborhood {n : ℕ} {y : Fin n → ℝ} {i j : Fin n}
    (hij : y i<y j) (hmin : ∀ l, y i≤y l) (hmax : ∀ l, y l≤y j)
    {M : ℝ} (hM : -(n:ℝ)*Real.log ((∑ l, (y l-y i))/n)<M) :
    ∃ B>0, ∀ {b c μ : ℝ}, B<b → 0<c →
      UnivariateML.PGWEnvelope.logProduct y b c μ<M := by
  obtain ⟨B,hB,h⟩ := UnivariateML.PGWEnvelope.strict_threshold_tail hij hmin hmax M
  have hD : 0<∑ l, (y l-y i) :=
    Finset.sum_pos' (fun l _ ↦ sub_nonneg.mpr (hmin l))
      ⟨j,Finset.mem_univ _,sub_pos.mpr hij⟩
  refine ⟨B,hB,?_⟩
  intro b c μ hb hc
  by_contra! hm
  have hh := h hb hc hm
  have hu := pgw_threshold_mean_upper (Fin.pos i) y (mul_pos (hB.trans hb) hc) hmin hD
  linarith

/-- For a block whose inverse-Weibull and power traces are strictly below M,
both extreme shape regions of the *finite* exponentiated Weibull
likelihood are uniformly below M, over every scale and exponent. -/
theorem expweibull_shape_neighborhoods {n : ℕ} {x : Fin n → ℝ}
    (hn : 0<n) (hx : ∀ i, 0<x i) (hne : ∃ i j, x i≠x j)
    {T M : ℝ} (hT : ∀ i, Real.log (x i)≤T)
    (htop : ∃ i, Real.log (x i)=T)
    (hI : ∀ p∈UnivariateML.Weibull.domain,
      UnivariateML.Weibull.Inverse.logLik x p.1 p.2<M)
    (hP : UnivariateML.EVExpWeibull.physicalPowerValue x T<M) :
    (∀ᶠ b : ℝ in 𝓝[>] 0, ∀ a>0, ∀ c>0,
      UnivariateML.ShapeFacesExpWeibull.logLik x b a c<M) ∧
    (∀ᶠ b : ℝ in atTop, ∀ a>0, ∀ c>0,
      UnivariateML.ShapeFacesExpWeibull.logLik x b a c<M) := by
  obtain ⟨p,hp,_,h₀,hinf⟩ :=
    UnivariateML.EVExpWeibull.profile_face_limits hn hx hne hT htop
  have hbound (b : ℝ) (hb : 0<b) (a : ℝ) (ha : 0<a) (c : ℝ) (hc : 0<c) :
      UnivariateML.ShapeFacesExpWeibull.logLik x b a c≤
        UnivariateML.EVExpWeibull.shapeProfile x b := by
    obtain ⟨q,hq,hm⟩ := UnivariateML.ShapeFacesExpWeibull.held_shape_attains hn hx hb hne
    apply le_csSup
    · refine ⟨UnivariateML.ShapeFacesExpWeibull.logLik x b q.1 q.2,?_⟩
      rintro v ⟨r,hr,rfl⟩
      exact hm hr
    · exact ⟨(a,c),⟨ha,hc⟩,rfl⟩
  constructor
  · filter_upwards [h₀.eventually (Iio_mem_nhds (hI p hp)),self_mem_nhdsWithin] with b hb hpos
    exact fun a ha c hc ↦ (hbound b hpos a ha c hc).trans_lt hb
  · filter_upwards [hinf.eventually (Iio_mem_nhds hP),eventually_gt_atTop (0:ℝ)] with b hb hpos
    exact fun a ha c hc ↦ (hbound b hpos a ha c hc).trans_lt hb

end Asymptotics.WeibullClan

end
