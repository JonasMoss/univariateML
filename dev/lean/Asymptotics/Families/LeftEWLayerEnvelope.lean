module
public import Asymptotics.Families.LeftEWLayerSlope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LeftEWLayerEnvelope
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open LeftEWLayerProcess LeftEWLayerSlope LeftEWLayerLaw

variable {d R S : ℝ}
local notation "T" => Window d R S

noncomputable def branch (H : C(T,ℝ)) (p : T) (t : ℝ) :=
  H p-loss (exp ((p.2:ℝ)-t/(p.1:ℝ)))

noncomputable def envelope (H : C(T,ℝ)) (t : ℝ) :=
  sSup (insert 0 (range (fun p : T ↦ branch H p t)))

theorem bdd (H : C(T,ℝ)) (t : ℝ) :
    BddAbove (insert 0 (range (fun p : T ↦ branch H p t))) := by
  refine ⟨‖H‖,?_⟩
  intro a ha
  rcases mem_insert_iff.mp ha with rfl|⟨p,rfl⟩
  · exact norm_nonneg _
  · unfold branch
    have h := ContinuousMap.norm_coe_le_norm H p
    rw [Real.norm_eq_abs] at h
    linarith [le_abs_self (H p),loss_nonneg (exp_pos ((p.2:ℝ)-t/(p.1:ℝ))).le]

theorem envelope_nonneg (H : C(T,ℝ)) (t : ℝ) : 0≤envelope H t :=
  le_csSup (bdd H t) (mem_insert _ _)

theorem branch_le (H : C(T,ℝ)) (p : T) (t : ℝ) :
    branch H p t≤envelope H t :=
  le_csSup (bdd H t) (mem_insert_of_mem _ (mem_range_self p))

theorem branch_deriv (H : C(T,ℝ)) (p : T) (hd : 0<d) (t : ℝ) :
    HasDerivAt (branch H p) (markSlope (p.1,p.2) t) t := by
  have h := (shifted_deriv (z:=(p.2:ℝ)) (g:=t) (hd.trans_le p.1.prop.1)).const_add (H p)
  unfold branch markSlope
  convert h using 1

theorem envelope_monotone (H : C(T,ℝ)) (hd : 0<d) : Monotone (envelope H) := by
  intro x y hxy
  apply csSup_le (insert_nonempty _ _)
  intro v hv
  rcases mem_insert_iff.mp hv with rfl|⟨p,rfl⟩
  · exact envelope_nonneg H y
  · apply le_trans _ (branch_le H p y)
    apply monotone_of_deriv_nonneg (fun t ↦ (branch_deriv H p hd t).differentiableAt) _ hxy
    intro t
    rw [(branch_deriv H p hd t).deriv]
    exact (markSlope_pos ((p.1:ℝ),(p.2:ℝ)) (hd.trans_le p.1.prop.1) t).le

theorem slope_of_active (H : C(T,ℝ)) (hd : 0<d) {t : ℝ}
    (hE : DifferentiableAt ℝ (envelope H) t)
    (p : T) (hp : envelope H t=branch H p t) :
    deriv (envelope H) t=markSlope (p.1,p.2) t := by
  have h := hE.hasDerivAt.sub (branch_deriv H p hd t)
  have hm : IsLocalMin (fun y ↦ envelope H y-branch H p y) t := by
    apply Eventually.of_forall
    intro y
    change envelope H t-branch H p t≤envelope H y-branch H p y
    rw [hp,sub_self]
    exact sub_nonneg.mpr (branch_le H p y)
  exact sub_eq_zero.mp (hm.hasDerivAt_eq_zero h)

theorem no_sharp_tie (H : C(T,ℝ)) (hd : 0<d) {t : ℝ}
    (hE : DifferentiableAt ℝ (envelope H) t) (p : T)
    (hp : envelope H t=branch H p t) : 0<envelope H t := by
  by_contra! h
  have he : envelope H t=0 := le_antisymm h (envelope_nonneg H t)
  have hm : IsLocalMin (envelope H) t := by
    exact Eventually.of_forall fun y ↦ he.symm ▸ envelope_nonneg H y
  have hz := hm.hasDerivAt_eq_zero hE.hasDerivAt
  have hs := slope_of_active H hd hE p hp
  rw [hz] at hs
  exact (markSlope_pos ((p.1:ℝ),(p.2:ℝ)) (hd.trans_le p.1.prop.1) t).ne' hs.symm

theorem ae_equal_active_slopes (H : C(T,ℝ)) (hd : 0<d) :
    ∀ᵐ t ∂volume, (∀ p : T,envelope H t=branch H p t → 0<envelope H t) ∧
      ∀ p q : T,envelope H t=branch H p t → envelope H t=branch H q t →
        markSlope (p.1,p.2) t=markSlope (q.1,q.2) t := by
  filter_upwards [(envelope_monotone H hd).ae_differentiableAt] with t ht
  exact ⟨fun p hp ↦ no_sharp_tie H hd ht p hp,
    fun p q hp hq ↦ (slope_of_active H hd ht p hp).symm.trans (slope_of_active H hd ht q hq)⟩

noncomputable def value (f : C(T,ℝ)) := sSup (insert 0 (range f))

theorem value_bdd (f : C(T,ℝ)) : BddAbove (insert 0 (range f)) := by
  refine ⟨‖f‖,?_⟩
  rintro a ha
  rcases mem_insert_iff.mp ha with rfl|⟨p,rfl⟩
  · exact norm_nonneg _
  · exact (le_abs_self _).trans (by simpa [Real.norm_eq_abs] using ContinuousMap.norm_coe_le_norm f p)

theorem value_nonneg (f : C(T,ℝ)) : 0≤value f :=
  le_csSup (value_bdd f) (mem_insert _ _)

theorem value_ge (f : C(T,ℝ)) (p : T) : f p≤value f :=
  le_csSup (value_bdd f) (mem_insert_of_mem _ (mem_range_self p))

theorem value_continuous : Continuous (value (d:=d) (R:=R) (S:=S)) := by
  apply LipschitzWith.continuous (K:=1)
  apply LipschitzWith.of_dist_le_mul
  intro f g
  simp only [NNReal.coe_one,one_mul,Real.dist_eq,dist_eq_norm]
  apply abs_le.mpr
  have h (f g : C(T,ℝ)) : value f≤value g+‖f-g‖ := by
    apply csSup_le (insert_nonempty _ _)
    rintro a ha
    rcases mem_insert_iff.mp ha with rfl|⟨p,rfl⟩
    · linarith [value_nonneg g,norm_nonneg (f-g)]
    · have H := ContinuousMap.norm_coe_le_norm (f-g) p
      rw [ContinuousMap.sub_apply,Real.norm_eq_abs] at H
      linarith [value_ge g p,le_abs_self (f p-g p)]
  have hfg := h f g
  have hgf := h g f
  rw [norm_sub_rev] at hgf
  constructor <;> linarith

def goodActive (f g : C(T,ℝ)) : Prop :=
  (∀ p : T,value f=f p → 0<value f) ∧
    ∀ p q : T,value f=f p → value f=f q → g p=g q

theorem goodActive_measurable : MeasurableSet {z : C(T,ℝ)×C(T,ℝ) | goodActive z.1 z.2} := by
  let A : Set ((C(T,ℝ)×C(T,ℝ))×T) := {z | value z.1.1=z.1.1 z.2 ∧ value z.1.1=0}
  have hA : IsClosed A := (isClosed_eq (value_continuous.comp continuous_fst.fst)
    (continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd))).inter
    (isClosed_eq (value_continuous.comp continuous_fst.fst) continuous_const)
  let B (n : ℕ) : Set ((C(T,ℝ)×C(T,ℝ))×(T×T)) := {z |
    value z.1.1=z.1.1 z.2.1 ∧ value z.1.1=z.1.1 z.2.2 ∧
      1/(n+1:ℝ)≤ |z.1.2 z.2.1-z.1.2 z.2.2|}
  have hB (n : ℕ) : IsClosed (B n) := by
    have c1 : Continuous (fun z : (C(T,ℝ)×C(T,ℝ))×(T×T) ↦ z.1.2 z.2.1) :=
      continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd.fst)
    have c2 : Continuous (fun z : (C(T,ℝ)×C(T,ℝ))×(T×T) ↦ z.1.2 z.2.2) :=
      continuous_eval.comp (continuous_fst.snd.prodMk continuous_snd.snd)
    refine (isClosed_eq (value_continuous.comp continuous_fst.fst)
      (continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd.fst))).inter
      ((isClosed_eq (value_continuous.comp continuous_fst.fst)
        (continuous_eval.comp (continuous_fst.fst.prodMk continuous_snd.snd))).inter
        (isClosed_le continuous_const (c1.sub c2).abs))
  have he : {z : C(T,ℝ)×C(T,ℝ) | goodActive z.1 z.2} =
      (Prod.fst '' A ∪ ⋃ n,Prod.fst '' B n)ᶜ := by
    classical
    ext z
    constructor
    · rintro ⟨h1,h2⟩ hz
      rcases hz with ⟨⟨f,p⟩,hp,rfl⟩|hn
      · exact (h1 p hp.1).ne' hp.2
      · obtain ⟨n,⟨f,p,q⟩,⟨hp,hq,hh⟩,rfl⟩ := mem_iUnion.mp hn
        rw [h2 p q hp hq,sub_self,abs_zero] at hh
        exact (not_le.mpr (by positivity)) hh
    · intro hz
      refine ⟨fun p hp ↦ ?_,fun p q hp hq ↦ ?_⟩
      · by_contra! h
        exact hz (Or.inl ⟨(z,p),⟨hp,le_antisymm h (value_nonneg _)⟩,rfl⟩)
      · by_contra h
        have hpos : 0 < |z.2 p-z.2 q| := abs_pos.mpr (sub_ne_zero.mpr h)
        obtain ⟨n,hn⟩ := exists_nat_gt (1 / |z.2 p-z.2 q|)
        have H : 1/(n+1:ℝ)≤ |z.2 p-z.2 q| := by
          apply (div_le_iff₀ (by positivity)).mpr
          have H := (div_lt_iff₀ hpos).mp hn
          nlinarith
        exact hz (Or.inr (mem_iUnion.mpr ⟨n,⟨(z,p,q),⟨hp,hq,H⟩,rfl⟩⟩))
  rw [he]
  exact ((isClosedMap_fst_of_compactSpace A hA).measurableSet.union
    (MeasurableSet.iUnion fun n ↦ (isClosedMap_fst_of_compactSpace (B n) (hB n)).measurableSet)).compl

noncomputable def markPath (hd : 0<d) (t : ℝ) : C(T,ℝ) :=
  ⟨fun p ↦ loss (exp ((p.2:ℝ)-t/(p.1:ℝ))),loss_continuous.comp (continuous_exp.comp
    ((continuous_subtype_val.comp continuous_snd).sub
      (continuous_const.div (continuous_subtype_val.comp continuous_fst)
        (fun p ↦ (hd.trans_le p.1.prop.1).ne'))))⟩

noncomputable def slopePath (hd : 0<d) (t : ℝ) : C(T,ℝ) := by
  let u (p : T) := exp ((p.2:ℝ)-t/(p.1:ℝ))
  have hu : Continuous u := continuous_exp.comp
    ((continuous_subtype_val.comp continuous_snd).sub
      (continuous_const.div (continuous_subtype_val.comp continuous_fst)
        (fun p ↦ (hd.trans_le p.1.prop.1).ne')))
  exact ⟨fun p ↦ markSlope (p.1,p.2) t,
    (hu.mul (slope_continuous.comp hu)).div (continuous_subtype_val.comp continuous_fst)
      (fun p ↦ (hd.trans_le p.1.prop.1).ne')⟩

theorem markPath_measurable (hd : 0<d) : Measurable (markPath (R:=R) (S:=S) hd) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  exact (loss_continuous.comp (continuous_exp.comp
    (continuous_const.sub (continuous_id.div_const (p.1:ℝ))))).measurable

theorem slopePath_measurable (hd : 0<d) : Measurable (slopePath (R:=R) (S:=S) hd) := by
  apply ContinuousMap.measurable_iff_eval.mpr
  intro p
  have hc : Continuous (fun t : ℝ ↦ exp ((p.2:ℝ)-t/(p.1:ℝ))) :=
    continuous_exp.comp (continuous_const.sub (continuous_id.div_const _))
  exact ((hc.mul (slope_continuous.comp hc)).div_const _).measurable

theorem ae_goodActive (H : C(T,ℝ)) (hd : 0<d) :
    ∀ᵐ t ∂volume,goodActive (H-markPath hd t) (slopePath hd t) := by
  filter_upwards [ae_equal_active_slopes H hd] with t ht
  have h : value (H-markPath hd t)=envelope H t := by rfl
  unfold goodActive
  rw [h]
  exact ht

#print axioms ae_goodActive
#print axioms ae_equal_active_slopes
end Asymptotics.LeftEWLayerEnvelope
