module

public import Asymptotics.Families.FKMLContactTripleLeftStep
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Analytic continuation through a pinned FKML contact

Issue #142. With unit left shape, the gap extends to negative probabilities
by the formula u + tail t (1-u). Its derivative at zero is two, so the
inverse is analytic jointly in scale, opposite shape and probability.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

private theorem extend (t u : ℝ) : gap 1 t u = u + tail t (1-u) := by
  rw [gap,rpow_one,one_mul]
  rfl

private theorem extended_deriv (t : ℝ) {u : ℝ} (hu : u < 1) :
    HasDerivAt (gap 1 t) (1+(1-u)^(t-1)) u := by
  have hd := (tail_deriv t (sub_pos.mpr hu)).comp u ((hasDerivAt_id' u).const_sub 1)
  simp_rw [show gap 1 t = fun v ↦ v + tail t (1-v) from funext (extend t)]
  simpa [Function.comp_def] using (hasDerivAt_id' u).fun_add hd

private theorem extended_mono (t : ℝ) : StrictMonoOn (gap 1 t) (Iio 1) := by
  apply strictMonoOn_of_deriv_pos (convex_Iio _)
  · exact fun u hu ↦ (extended_deriv t hu).continuousAt.continuousWithinAt
  intro u hu
  have h : u < 1 := interior_subset hu
  rw [(extended_deriv t h).deriv]
  exact add_pos one_pos (rpow_pos_of_pos (sub_pos.mpr h) _)

private theorem zero_gap (t : ℝ) : gap 1 t 0 = 0 := by
  simp [extend,tail]

private def evalGap (t : ℝ) (z : V × ℝ) := (1+z.1 0)*gap 1 (t+z.1 1) z.2

private theorem evalGap_zero (t u : ℝ) : evalGap t (0,u) = gap 1 t u := by
  simp [evalGap]

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

private theorem coord (i : Fin 2) :
    AnalyticAt ℝ (fun z : V × ℝ ↦ z.1 i) (0,0) :=
  ((pr i).analyticAt _).comp (x := (0,0)) analyticAt_fst

private theorem evalGap_analytic (t : ℝ) : AnalyticAt ℝ (evalGap t) (0,0) := by
  have hr : AnalyticAt ℝ (fun z : V × ℝ ↦ 1-z.2) (0,0) := analyticAt_const.sub analyticAt_snd
  unfold evalGap
  simp_rw [extend]
  exact (analyticAt_const.add (coord 0)).mul (analyticAt_snd.add
    (tail_analytic (analyticAt_const.add (coord 1)) hr (by norm_num)))

private theorem evalGap_column (t : ℝ) : fderiv ℝ (evalGap t) (0,0) (0,1) = 2 := by
  have hpath : HasDerivAt (fun u : ℝ ↦ ((0 : V),u)) (0,1) 0 :=
    (hasDerivAt_const _ _).prodMk (hasDerivAt_id _)
  have h := (evalGap_analytic t).differentiableAt.hasFDerivAt.comp_hasDerivAt 0 hpath
  have hd : HasDerivAt (gap 1 t) (fderiv ℝ (evalGap t) (0,0) (0,1)) 0 := by
    simpa [Function.comp_def,evalGap_zero] using h
  simpa [one_add_one_eq_two] using hd.unique (extended_deriv t zero_lt_one)

open ContinuousLinearMap in
private theorem inverse_aux (t : ℝ) :
    ∃ G : V × ℝ → ℝ, AnalyticAt ℝ G (0,0) ∧ G (0,0) = 0 ∧
      ∀ᶠ z in 𝓝 ((0:V),(0:ℝ)), (1+z.1 0)*gap 1 (t+z.1 1) (G z) = gap 1 t z.2 := by
  let a : V × ℝ := (0, 0)
  let Q := evalGap t
  let F : V × ℝ → V × ℝ := fun z ↦ (z.1, Q z)
  have hQ : AnalyticAt ℝ Q a := evalGap_analytic t
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ V ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ V ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  have hc : 0 < fderiv ℝ Q a (0, 1) := by
    rw [show fderiv ℝ Q a (0,1) = 2 from evalGap_column t]
    norm_num
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot'.mpr
    intro z hz
    change (z.1, fderiv ℝ Q a z) = (0, 0) at hz
    have h₁ : z.1 = 0 := congrArg Prod.fst hz
    have h₂ : fderiv ℝ Q a z = 0 := congrArg Prod.snd hz
    have hz' : z = z.2 • ((0, 1) : V × ℝ) := by ext <;> simp [h₁]
    rw [hz', map_smul, smul_eq_mul] at h₂
    exact Prod.ext h₁ ((mul_eq_zero.mp h₂).resolve_right hc.ne')
  have hsurj : A.range = ⊤ :=
    LinearMap.range_eq_top.mpr (LinearMap.injective_iff_surjective.mp
      (LinearMap.ker_eq_bot.mp hinj))
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) := R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  let j : V × ℝ → V × ℝ := fun z ↦ (z.1, Q (0, z.2))
  have hj₀ : AnalyticAt ℝ (fun z : V × ℝ ↦ ((0 : V), z.2)) a :=
    analyticAt_const.prod analyticAt_snd
  have hj : AnalyticAt ℝ j a := analyticAt_fst.prod
    (hQ.comp (x := a) (g := Q) (f := fun z : V × ℝ ↦ (0, z.2)) hj₀)
  let G := fun z ↦ (R.symm (j z)).2
  have hg : AnalyticAt ℝ G a := analyticAt_snd.comp (hR.comp (x := a) (f := j) hj)
  have hz : G a = 0 := congrArg Prod.snd (show R.symm (F a) = a from R.left_inv ha)
  refine ⟨G, hg, hz, ?_⟩
  have hr : j a ∈ R.target := R.mapsTo ha
  filter_upwards [hj.continuousAt.eventually (R.open_target.mem_nhds hr)] with z hh
  have hEq : F (R.symm (j z)) = j z := R.right_inv hh
  have h₁ : (R.symm (j z)).1 = z.1 :=
    (congrArg Prod.fst hEq : (F (R.symm (j z))).1 = (j z).1)
  have h₂ : evalGap t ((R.symm (j z)).1,G z) = evalGap t (0,z.2) := congrArg Prod.snd hEq
  rw [h₁,evalGap_zero] at h₂
  exact h₂

theorem shifted_physical (t : ℝ) (z : V) (u : ℝ) :
    physical (shifted t z) u = (1+z 0)*gap 1 (t+z 1) u := by
  rw [extend]
  simp only [physical,shifted,show tail 1 u = 1-u by simp [tail]]
  ring

private theorem weight_formula (t : ℝ) (z : V) {u v : ℝ}
    (he : (1+z 0)*gap 1 (t+z 1) v = gap 1 t u)
    (hz : 0 < 1+z 0) (hv : v ∈ Ico (0:ℝ) 1)
    (hdom : v = 0 → shifted t z ∈ domain) :
    0 < density (gap 1 t u) (shifted t z) ∧
    log (density (gap 1 t u) (shifted t z)) = -log (1+z 0)-log (1+(1-v)^(t+z 1-1)) := by
  have hh : density (gap 1 t u) (shifted t z) = ((1+z 0)*(1+(1-v)^(t+z 1-1)))⁻¹ := by
    rw [← he,← shifted_physical]
    rcases hv.1.eq_or_lt with hv₀|hv₀
    · subst v
      rw [shifted_physical,zero_gap,mul_zero,
        contact_eq (hdom rfl) (Or.inl ⟨rfl,(sub_self _).symm⟩)]
      simp [shifted,mul_comm,one_add_one_eq_two]
    rw [density_formula (q:=shifted t z) hz ⟨hv₀,hv.2⟩]
    simp [FKMLGlobal.weight,shifted]
  have hp := add_pos one_pos (rpow_pos_of_pos (sub_pos.mpr hv.2) (t+z 1-1))
  rw [hh,log_inv,log_mul hz.ne' hp.ne']
  exact ⟨inv_pos.mpr (mul_pos hz hp),by ring⟩

private theorem inverse_sign {t u v s b : ℝ} (hs : 0 < s)
    (hu : u < 1) (hv : v < 1) (he : s*gap 1 b v = gap 1 t u) :
    (u = 0 → v = 0) ∧ (0 < u → 0 < v) := by
  constructor
  · intro h
    rw [h,zero_gap] at he
    exact (extended_mono b).injOn hv (show (0:ℝ) < 1 from zero_lt_one)
      (((mul_eq_zero.mp he).resolve_left hs.ne').trans (zero_gap b).symm)
  intro h
  have h₁ := extended_mono t (show (0:ℝ) < 1 from zero_lt_one) hu h
  rw [zero_gap,← he] at h₁
  have h₂ := pos_of_mul_pos_right h₁ hs.le
  exact (extended_mono b).lt_iff_lt (show (0:ℝ) < 1 from zero_lt_one) hv |>.mp
    ((zero_gap b).trans_lt h₂)

private theorem scale_nhds :
    ∀ᶠ z in 𝓝 ((0:V),(0:ℝ)), 0 < 1+z.1 0 :=
  (continuousAt_const.add (coord 0).continuousAt).eventually (lt_mem_nhds (by simp))

theorem left_inverse (t : ℝ) :
    ∃ G : V × ℝ → ℝ, AnalyticAt ℝ G (0,0) ∧ G (0,0) = 0 ∧
      ∀ᶠ z in 𝓝 ((0:V),(0:ℝ)),
        (1+z.1 0)*gap 1 (t+z.1 1) (G z) = gap 1 t z.2 ∧
        (z.2 = 0 → G z = 0) ∧ (0 ≤ z.2 → G z ∈ Ico (0:ℝ) 1 ∧
          (shifted t z.1 ∈ domain → 0 < density (gap 1 t z.2) (shifted t z.1) ∧
            log (density (gap 1 t z.2) (shifted t z.1)) =
              -log (1+z.1 0)-log (1+(1-G z)^(t+z.1 1-1)))) := by
  obtain ⟨G,hg,h₀,he⟩ := inverse_aux t
  refine ⟨G,hg,h₀,?_⟩
  filter_upwards [he,scale_nhds,hg.continuousAt.eventually
    (gt_mem_nhds (h₀.trans_lt zero_lt_one)),continuousAt_snd.eventually (gt_mem_nhds zero_lt_one)]
    with z hz hs hv hu
  have h := inverse_sign hs hu hv hz
  refine ⟨hz,h.1,fun hn ↦ ?_⟩
  have hG : G z ∈ Ico (0:ℝ) 1 :=
    ⟨hn.eq_or_lt.elim (fun hh ↦ (h.1 hh.symm).ge) (fun hh ↦ (h.2 hh).le),hv⟩
  exact ⟨hG,fun hq ↦ weight_formula t z.1 hz hs hG (fun _ ↦ hq)⟩

theorem left_log (t : ℝ) :
    ∃ F : V × ℝ → ℝ, AnalyticAt ℝ F (0,0) ∧
      (∀ᶠ z in 𝓝 ((0:V),(0:ℝ)), 0 ≤ z.2 → shifted t z.1 ∈ domain →
        0 < density (gap 1 t z.2) (shifted t z.1) ∧
        log (density (gap 1 t z.2) (shifted t z.1)) = F z) ∧
      (∀ᶠ p in 𝓝[>] (0:ℝ), ∀ᶠ z in 𝓝 (0:V), F (z,p) = logAt (trueParam 1 t) p (step z)) ∧
      (∀ᶠ z in 𝓝 (0:V), F (z,0) = -log (1+z 0)-log 2) := by
  obtain ⟨G,hg,hg₀,he⟩ := left_inverse t
  let F := fun z : V × ℝ ↦ -log (1+z.1 0)-log (1+(1-G z)^(t+z.1 1-1))
  have ha : AnalyticAt ℝ (fun z : V × ℝ ↦ 1+z.1 0) (0,0) := analyticAt_const.add (coord 0)
  have hb : AnalyticAt ℝ (fun z : V × ℝ ↦ 1+(1-G z)^(t+z.1 1-1)) (0,0) :=
    analyticAt_const.add (pow_analytic (analyticAt_const.sub hg)
      ((analyticAt_const.add (coord 1)).sub analyticAt_const) (by simp [hg₀]))
  have hf : AnalyticAt ℝ F (0,0) := ((analyticAt_log (by simp)).comp ha).neg.sub
    ((analyticAt_log (by simp [hg₀])).comp hb)
  refine ⟨F,hf,?_,?_,?_⟩
  · filter_upwards [he] with z hz hu hq
    exact (hz.2.2 hu).2 hq
  · have h := he.and scale_nhds
    rw [nhds_prod_eq] at h
    obtain ⟨U,hU,W,hW,hUW⟩ := eventually_prod_iff.mp h
    filter_upwards [mem_nhdsWithin_of_mem_nhds hW,Ioo_mem_nhdsGT zero_lt_one]
      with p hp hp'
    filter_upwards [hU] with z hz
    obtain ⟨⟨heq,_,hu⟩,hs⟩ := hUW hz hp
    have hv := (hu hp'.1.le).1
    have hpos := (inverse_sign hs hp'.2 hv.2 heq).2 hp'.1
    have hphys : physical (trueParam 1 t) p = gap 1 t p := by
      simpa [shifted,trueParam] using shifted_physical t 0 p
    rw [logAt,move_step t hs,hphys]
    exact (weight_formula t z heq hs hv (fun hh ↦ (hpos.ne' hh).elim)).2.symm
  have h : Tendsto (fun z : V ↦ (z,(0:ℝ))) (𝓝 0) (𝓝 (0,0)) :=
    tendsto_id.prodMk_nhds tendsto_const_nhds
  filter_upwards [h.eventually he] with z hz
  simp [F,hz.2.1 rfl,one_add_one_eq_two]

end Asymptotics.FKMLContact.Triple
