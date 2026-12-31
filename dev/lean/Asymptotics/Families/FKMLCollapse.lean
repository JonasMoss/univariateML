module

public import Asymptotics.Families.FKMLSupport
public import Asymptotics.Families.FKMLHalf
import all Asymptotics.Families.FKMLHalf
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # Collapse under FKML coordinate holds

## Deviations
The scale is free. A nonnegative held shape uses a surrogate exponent
larger than the sample size since its remote factors vanish faster than
any fixed power. Critical heights are compared over all admissible
standardized centers and limiting shapes.
-/

@[expose] public section
noncomputable section
open Set Filter Topology Real Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Collapse

variable {ι : Type} {L : Ultrafilter ι} {n : ℕ}
local notation "F" => (L : Filter ι)

def rate (n : ℕ) (a : ℝ) : ℝ := if a < 0 then 1 / (-a) else n + 1

def lead (n : ℕ) (a D : ℝ) : ℝ :=
  ((if a < 0 then 1 / (-a) else 0) / D) ^ (rate n a + 1)

private theorem rate_pos (n : ℕ) (a : ℝ) : 0 < rate n a := by
  unfold rate
  split
  · exact one_div_pos.mpr (neg_pos.mpr ‹a < 0›)
  positivity

private theorem tail_power (n : ℕ) {a : ℝ} (ha : a ≤ 0) {u : ι → ℝ}
    (hu : Tendsto u F (𝓝 0)) (hp : ∀ᶠ i in F, 0 < u i) :
    Tendsto (fun i ↦ u i ^ ((1 - a) / (rate n a + 1)) * tail a (u i)) F
      (𝓝 (if a < 0 then 1 / (-a) else 0)) := by
  rcases ha.eq_or_lt with rfl|h
  · simp only [sub_zero,lt_self_iff_false,ite_false,tail,ite_true,mul_neg]
    have he := tendsto_log_mul_rpow_nhdsGT_zero
      (show (0 : ℝ) < 1 / (rate n 0 + 1) by have := rate_pos n 0; positivity)
    simpa [mul_comm] using (he.comp (tendsto_nhdsWithin_iff.mpr ⟨hu,hp⟩)).neg
  rw [ite_eq_left h]
  have he : (1 - a) / (rate n a + 1) = -a := by
    rw [rate,ite_eq_left h,div_eq_iff (by have := neg_pos.mpr h; positivity)]
    field_simp [h.ne]
    ring
  have hh := ((hu.rpow_const (.inr (neg_pos.mpr h).le)).sub_const 1).div_const a
  rw [zero_rpow (neg_pos.mpr h).ne',zero_sub,neg_div,← div_neg] at hh
  refine hh.congr' ?_
  filter_upwards [hp] with i hi
  rw [he,tail,ite_eq_right h.ne,mul_div_assoc',mul_sub,mul_one,
    ← rpow_add hi,neg_add_cancel,rpow_zero]

private theorem tail_ratio (n : ℕ) {a D B : ℝ} {s d b u : ι → ℝ}
    (hs : Tendsto s F (𝓝 0)) (hd : Tendsto d F (𝓝 D)) (hD : 0 < D)
    (hb : Tendsto b F (𝓝 B))
    (he : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ 0 < s i ∧
      d i = s i * (tail a (u i) - tail (b i) (1 - u i))) :
    Tendsto (fun i ↦ (s i * ((u i) ^ (a - 1) + (1 - u i) ^ (b i - 1)))⁻¹ /
      s i ^ rate n a) F (𝓝 (lead n a D)) := by
  obtain ⟨hu,ha⟩ := pole (a:=fun _ ↦ a) tendsto_const_nhds hs hd hD (u:=u) (by
    filter_upwards [he] with i hi
    obtain ⟨h,h0,e⟩ := hi
    have hv := tail_pos_local (b i) (show 1 - u i ∈ Ioo (0 : ℝ) 1 from
      ⟨sub_pos.mpr h.2,sub_lt_self _ h.1⟩)
    exact ⟨h,by nlinarith⟩)
  have hv := hu.const_sub 1
  rw [sub_zero] at hv
  have ht := (tail_continuousAt (a:=B) (Or.inl one_pos)).tendsto.comp (hb.prodMk_nhds hv)
  have hm : Tendsto (fun i ↦ s i * tail a (u i)) F (𝓝 D) := by
    have e := hd.add (hs.mul ht)
    rw [zero_mul,add_zero] at e
    refine e.congr' ?_
    filter_upwards [he] with i hi
    simp only [Function.comp_apply,hi.2.2]
    ring
  have hmain := ((tail_power n ha hu (he.mono fun _ h ↦ h.1.1)).div hm hD.ne').rpow_const
    (.inr (show 0 ≤ rate n a + 1 by have := rate_pos n a; positivity))
  have ha' : 0 < 1 - a := by linarith
  have haux := ((hu.rpow_const (.inr ha'.le)).mul
    (hv.rpow (hb.sub_const 1) (.inl one_ne_zero))).const_add 1
  rw [zero_rpow ha'.ne',zero_mul,add_zero] at haux
  have H := hmain.div haux one_ne_zero
  rw [div_one] at H
  refine H.congr' ?_
  filter_upwards [he] with i hi
  obtain ⟨h,h0,_⟩ := hi
  have hp := h.1
  have hv' := sub_pos.mpr h.2
  have htp := tail_pos_local a h
  have hr := rate_pos n a
  simp only [Pi.div_apply]
  rw [mul_div_mul_right _ _ htp.ne',div_rpow (rpow_pos_of_pos hp _).le h0.le,
    ← rpow_mul hp.le,div_mul_cancel₀ _ (by positivity : rate n a + 1 ≠ 0),rpow_add_one h0.ne',
    show a - 1 = -(1 - a) by ring,rpow_neg hp.le]
  field_simp

variable {q : ι → Chart} {t x A B : ℝ}

private theorem left_ratio (n : ℕ) (hx : x < t)
    (hq : ∀ᶠ i in F, q i ∈ domain)
    (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    (ha : ∀ᶠ i in F, (q i).2.1 = A)
    (hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 B)) :
    Tendsto (fun i ↦ density x (q i) / (q i).1.2 ^ rate n A) F (𝓝 (lead n A (t - x))) := by
  rcases le_or_gt A 0 with h|h
  · have he : ∀ᶠ i in F, ∃ u ∈ Ioo (0 : ℝ) 1, physical (q i) u = x := by
      filter_upwards [hq,ha,hm.eventually (lt_mem_nhds hx)] with i hi hai hmi
      apply interior_witness hi (.inl (hai.trans_le h))
      rcases le_or_gt (q i).2.2 0 with e|e
      · exact Or.inl e
      exact Or.inr ((sub_neg.mpr hmi).trans (div_pos hi.1 e))
    classical
    let u := fun i ↦ if h : ∃ v ∈ Ioo (0 : ℝ) 1, physical (q i) v = x then h.choose else 0
    have hu : ∀ᶠ i in F, u i ∈ Ioo (0 : ℝ) 1 ∧ physical (q i) (u i) = x :=
      he.mono fun i hi ↦ by simpa only [u,dite_eq_left hi] using hi.choose_spec
    refine (tail_ratio n (u:=u) (a:=A) hs (hm.sub_const x) (sub_pos.mpr hx) hb ?_).congr' ?_
    · filter_upwards [hu,hq,ha] with i hi hz hai
      have e := hi.2
      rw [physical,hai] at e
      exact ⟨hi.1,hz.1,by linarith⟩
    filter_upwards [hu,hq,ha] with i hi hz hai
    rw [← hi.2,density_on hz hi.1,weight,hai]
  have h0 : lead n A (t - x) = 0 := by
    have := rate_pos n A
    simp [lead,h.not_gt,zero_rpow (show rate n A + 1 ≠ 0 by positivity)]
  rw [h0]
  have hl := hm.sub (hs.div_const A)
  rw [zero_div,sub_zero] at hl
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [hq,ha,hl.eventually (lt_mem_nhds hx)] with i hi hai hl'
  have e : density x (q i) = 0 := by
    apply le_antisymm _ (density_nonneg hi _)
    by_contra! hh
    have hw := ((density_pos_iff hi).mp hh).1
    rw [hai] at hw
    unfold side at hw
    rcases hw with hw|hw|hw <;> grind
  rw [e,zero_div]

private def reflect (z : Chart) : Chart := ((-z.1.1,z.1.2),z.2.2,z.2.1)

private theorem reflect_density (z : Chart) (hz : z ∈ domain) (x : ℝ) :
    density (-x) (reflect z) = density x z := by
  have hr : reflect z ∈ domain := ⟨hz.1,hz.2.2,hz.2.1⟩
  have aux (w : Chart) (hw : w ∈ domain) (y : ℝ) : density y w ≤ density (-y) (reflect w) := by
    have hw' : reflect w ∈ domain := ⟨hw.1,hw.2.2,hw.2.1⟩
    by_cases hu : ∃ u ∈ Ioo (0 : ℝ) 1, physical w u = y
    · obtain ⟨u,hu,rfl⟩ := hu
      have hv : 1 - u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩
      have he : -physical w u = physical (reflect w) (1 - u) := by
        simp only [physical,reflect,sub_sub_cancel]
        ring
      rw [he,density_on hw hu,density_on hw' hv]
      simp [weight,reflect,add_comm]
    by_cases hc : contact w y
    · have h : contact (reflect w) (-y) := by
        simp only [contact,reflect]
        rcases hc with ⟨e,rfl⟩|⟨e,rfl⟩
        · exact Or.inr ⟨e,by ring⟩
        exact Or.inl ⟨e,by ring⟩
      rw [contact_eq hw hc,contact_eq hw' h]
      exact le_rfl
    rw [density,dite_eq_right hu,ite_eq_right hc]
    exact density_nonneg hw' _
  exact le_antisymm (by simpa [reflect] using aux (reflect z) hr (-x)) (aux z hz x)

private theorem right_ratio (n : ℕ) (hx : t < x)
    (hq : ∀ᶠ i in F, q i ∈ domain)
    (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    (ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 A))
    (hb : ∀ᶠ i in F, (q i).2.2 = B) :
    Tendsto (fun i ↦ density x (q i) / (q i).1.2 ^ rate n B) F (𝓝 (lead n B (x - t))) := by
  have h := left_ratio n (q:=fun i ↦ reflect (q i)) (neg_lt_neg hx)
    (hq.mono fun _ hi ↦ ⟨hi.1,hi.2.2,hi.2.1⟩) hm.neg hs hb ha
  rw [neg_sub_neg] at h
  exact h.congr' (hq.mono fun i hi ↦ by rw [reflect_density _ hi]; rfl)

variable {m a b : Option ℝ}

/-- Each tie contributes −1. Free shapes have worst-case tail rate one. -/
def power (n : ℕ) (a b : Option ℝ) (t x : ℝ) : ℝ :=
  if x < t then rate n (a.getD (-1)) else if t < x then rate n (b.getD (-1)) else -1

def exponent (x : Fin n → ℝ) (a b : Option ℝ) (t : ℝ) :=
  ∑ j, power n a b t (x j)

/-- On an occupied side force the heaviest allowed tail. At a held
location only offset zero is available. -/
structure Face (x : Fin n → ℝ) (m a b : Option ℝ) (t : ℝ) (z : Chart) : Prop where
  center : t ∈ allowed m
  offset : m ≠ none → z.1.1 = 0
  scale : z.1.2 = 1
  mem : z ∈ domain ∩ holds none none a b
  left : ∀ j, x j < t → z.2.1 = a.getD (-1)
  right : ∀ j, t < x j → z.2.2 = b.getD (-1)

def coeff (n : ℕ) (a b : Option ℝ) (t x : ℝ) (z : Chart) :=
  if x < t then lead n (a.getD (-1)) (t - x)
  else if t < x then lead n (b.getD (-1)) (x - t) else density 0 z

def value (x : Fin n → ℝ) (a b : Option ℝ) (t : ℝ) (z : Chart) :=
  ∏ j, coeff n a b t (x j) z

private def norm (n : ℕ) (a b : Option ℝ) (t x : ℝ) (z : Chart) :=
  density x z / z.1.2 ^ power n a b t x

private theorem prod_norm (x : Fin n → ℝ) (a b : Option ℝ) (t : ℝ) {z : Chart}
    (hz : z ∈ domain) :
    (∏ j, norm n a b t (x j) z) = (∏ j, density (x j) z) / z.1.2 ^ exponent x a b t := by
  simp only [norm,Finset.prod_div_distrib,exponent,rpow_sum_of_pos hz.1]

private theorem central {z : Chart} (hz : z ∈ domain) (t : ℝ) :
    density 0 (((z.1.1 - t) / z.1.2,1),z.2) = z.1.2 * density t z := by
  let w : Chart := (((z.1.1 - t) / z.1.2,1),z.2)
  have hw : w ∈ domain := ⟨one_pos,hz.2⟩
  have hs := hz.1
  have he (u : ℝ) : physical w u = 0 ↔ physical z u = t := by
    simp only [w,physical,one_mul]
    field_simp
    constructor <;> intro e <;> linarith
  by_cases hu : ∃ u ∈ Ioo (0 : ℝ) 1, physical z u = t
  · obtain ⟨u,hu,h⟩ := hu
    have h₁ := density_on hw hu
    have h₂ := density_on hz hu
    rw [(he u).mpr h] at h₁
    rw [h] at h₂
    change density 0 w = _
    rw [h₁,h₂]
    simp only [weight,w,one_mul,mul_inv]
    rw [← mul_assoc,mul_inv_cancel₀ hs.ne',one_mul]
  have hu' : ¬ ∃ u ∈ Ioo (0 : ℝ) 1, physical w u = 0 :=
    fun ⟨u,h,h'⟩ ↦ hu ⟨u,h,(he u).mp h'⟩
  have hc : contact w 0 ↔ contact z t := by
    simp only [contact,w]
    field_simp
    grind
  change density 0 w = _
  rw [density,dite_eq_right hu',density,dite_eq_right hu,hc]
  split
  · simp only [w,mul_one]; field_simp
  simp

private def trial (t : ℝ) (z : Chart) (s : ℝ) : Chart := ((t + s * z.1.1,s),z.2)

private theorem trial_mem {x : Fin n → ℝ} {z : Chart} (hf : Face x m a b t z)
    {s : ℝ} (hs : 0 < s) : trial t z s ∈ domain ∩ holds m none a b := by
  refine ⟨⟨hs,hf.mem.1.2⟩,⟨?_,mem_univ _⟩,hf.mem.2.2⟩
  by_cases h : m = none
  · rw [h]; exact mem_univ _
  simpa [trial,hf.offset h] using hf.center

private theorem trial_limit {x : Fin n → ℝ} {z : Chart} (hf : Face x m a b t z)
    {s : ι → ℝ} (hs : Tendsto s F (𝓝 0)) (hp : ∀ᶠ i in F, 0 < s i) :
    Tendsto (fun i ↦ (∏ j, density (x j) (trial t z (s i))) / s i ^ exponent x a b t)
      F (𝓝 (value x a b t z)) := by
  have hm := (hs.mul_const z.1.1).const_add t
  rw [zero_mul,add_zero] at hm
  let Q := fun i ↦ trial t z (s i)
  have he : ∀ᶠ i in F, Q i ∈ domain := hp.mono fun _ h ↦ (trial_mem hf h).1
  have h (j : Fin n) : Tendsto (fun i ↦ norm n a b t (x j) (Q i)) F
      (𝓝 (coeff n a b t (x j) z)) := by
    unfold coeff norm power
    split
    · rename_i hj
      exact left_ratio n hj he hm hs (Eventually.of_forall fun _ ↦ hf.left j hj)
        (B:=z.2.2) tendsto_const_nhds
    split
    · rename_i hj
      exact right_ratio n hj he hm hs (A:=z.2.1) tendsto_const_nhds
        (Eventually.of_forall fun _ ↦ hf.right j hj)
    rename_i h₁ h₂
    have e : x j = t := by linarith
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hp,he] with i hi hqi
    have h' := central hqi t
    have eq : (((Q i).1.1 - t) / (Q i).1.2, (1 : ℝ)) = z.1 := by
      ext <;> simp [Q,trial,hi.ne',hf.scale]
    rw [eq] at h'
    rw [e,rpow_neg_one,div_inv_eq_mul,mul_comm]
    exact h'
  refine (tendsto_finsetProd (f:=fun j i ↦ norm n a b t (x j) (Q i))
    Finset.univ (fun j _ ↦ h j)).congr' ?_
  exact he.mono fun _ hi ↦ prod_norm x a b t hi

private theorem power_le {x : Fin n → ℝ} (he : exponent x a b t ≤ 0) (j : Fin n) :
    power n a b t (x j) < (n : ℝ) + 1 := by
  have aux (i : Fin n) : 0 ≤ power n a b t (x i) + 1 := by
    unfold power
    split_ifs <;> norm_num
    all_goals have := rate_pos n (a.getD (-1)); have := rate_pos n (b.getD (-1)); positivity
  have h := Finset.single_le_sum (f:=fun i ↦ power n a b t (x i) + 1) (fun i _ ↦ aux i)
    (Finset.mem_univ j)
  rw [Finset.sum_add_distrib,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul] at h
  unfold exponent at he
  linarith

private theorem lead_pos {a D : ℝ} (h : rate n a < (n : ℝ) + 1) (hd : 0 < D) :
    0 < lead n a D := by
  have ha : a < 0 := by by_contra he; simp [rate,he] at h
  rw [lead,ite_eq_left ha]
  exact rpow_pos_of_pos (div_pos (one_div_pos.mpr (neg_pos.mpr ha)) hd) _

private theorem positive_face {x : Fin n → ℝ} (ht : t ∈ allowed m) (ha : Valid a) (hb : Valid b)
    (he : exponent x a b t ≤ 0) :
    ∃ z, Face x m a b t z ∧ 0 < value x a b t z := by
  let z : Chart := ((0,1),a.getD (-1),b.getD (-1))
  have hz : z ∈ domain := ⟨one_pos,ha,hb⟩
  refine ⟨z,⟨ht,fun _ ↦ rfl,rfl,⟨hz,⟨mem_univ _,mem_univ _⟩,default_mem _ _,default_mem _ _⟩,
    fun _ _ ↦ rfl,fun _ _ ↦ rfl⟩,Finset.prod_pos fun j _ ↦ ?_⟩
  have h := power_le he j
  unfold power at h
  unfold coeff
  split
  · rename_i hl
    exact lead_pos (by simpa [hl] using h) (sub_pos.mpr hl)
  split
  · rename_i hl hr
    exact lead_pos (by simpa [hl,hr] using h) (sub_pos.mpr hr)
  have hs (a : ℝ) : side 1 a (0 - 0) := by
    rcases le_or_gt a 0 with h|h
    · exact Or.inl h
    exact Or.inr (.inl (by simpa using one_div_pos.mpr h))
  exact (density_pos_iff hz).mpr ⟨hs _,hs _⟩

/-- Negative exponent forces arbitrarily large products at this level. -/
theorem unbounded_of_neg {x : Fin n → ℝ} (ht : t ∈ allowed m) (ha : Valid a) (hb : Valid b)
    (he : exponent x a b t < 0) (M : ℝ) :
    ∃ z ∈ domain ∩ holds m none a b, M < ∏ j, density (x j) z := by
  obtain ⟨z,hf,hv⟩ := positive_face ht ha hb he.le
  let l := Ultrafilter.of (𝓝[>] (0 : ℝ))
  have h : Tendsto id (l : Filter ℝ) (𝓝[>] (0 : ℝ)) := Ultrafilter.of_le _
  obtain ⟨hs,hp⟩ := tendsto_nhdsWithin_iff.mp h
  have hl := trial_limit hf hs hp
  have hh := (tendsto_rpow_neg_nhdsGT_zero he).comp h
  obtain ⟨s,h0,h1,h2⟩ := (hp.and ((hl.eventually (lt_mem_nhds (half_lt_self hv))).and
    (hh.eventually (eventually_gt_atTop (M / (value x a b t z / 2)))))).exists
  refine ⟨_,trial_mem hf h0,?_⟩
  exact ((div_lt_iff₀ (half_pos hv)).mp h2).trans
    (by rw [mul_comm]; exact (lt_div_iff₀ (rpow_pos_of_pos h0 _)).mp h1)

/-- At zero exponent every admissible limiting height is approachable. -/
theorem sharp {x : Fin n → ℝ} {z : Chart} (hf : Face x m a b t z)
    (he : exponent x a b t = 0) {c δ : ℝ} (hc : c < value x a b t z) (hδ : 0 < δ) :
    ∃ w ∈ domain ∩ holds m none a b, w.1.2 < δ ∧ c < ∏ j, density (x j) w := by
  let l := Ultrafilter.of (𝓝[>] (0 : ℝ))
  have h : Tendsto id (l : Filter ℝ) (𝓝[>] (0 : ℝ)) := Ultrafilter.of_le _
  obtain ⟨hs,hp⟩ := tendsto_nhdsWithin_iff.mp h
  have hl := trial_limit hf hs hp
  simp only [he,rpow_zero,div_one] at hl
  obtain ⟨s,h0,h1,h2⟩ := (hp.and ((hs.eventually (gt_mem_nhds hδ)).and
    (hl.eventually (lt_mem_nhds hc)))).exists
  exact ⟨_,trial_mem hf h0,h1,h2⟩

private theorem piece (n : ℕ) (x : ℝ)
    (hq : ∀ᶠ i in F, q i ∈ domain ∩ holds m none a b)
    (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    (ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 A))
    (hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 B)) :
    ∃ Z, 0 ≤ Z ∧ Tendsto (fun i ↦ norm n a b t x (q i)) F (𝓝 Z) ∧
      (0 < Z → (x < t → A = a.getD (-1) ∧ Z ≤ lead n (a.getD (-1)) (t - x)) ∧
        (t < x → B = b.getD (-1) ∧ Z ≤ lead n (b.getD (-1)) (x - t))) := by
  have hd := hq.mono fun _ h ↦ h.1
  obtain ⟨Z,hZ,hz⟩ := factor_limit hd hm x
  have eq (v : ℝ) (hv : 0 < v) : lead n (-1) v = (v ^ 2)⁻¹ := by
    norm_num [lead,rate,show (1 : ℝ) + 1 = ((2 : ℕ) : ℝ) by norm_num,one_div,inv_pow]
  rcases lt_trichotomy x t with l|e|r
  · cases a with
    | some u =>
      have he : ∀ᶠ i in F, (q i).2.1 = u := hq.mono fun _ h ↦ h.2.2.1
      have hh := left_ratio n l hd hm hs he hb
      have h0 := ge_of_tendsto hh (b:=0) (hd.mono fun i h ↦
        div_nonneg (density_nonneg h _) (rpow_pos_of_pos h.1 _).le)
      refine ⟨_,h0,by simpa [norm,power,l] using hh,fun _ ↦
        ⟨fun _ ↦ ⟨?_,le_rfl⟩,fun h ↦ (l.not_ge h.le).elim⟩⟩
      exact tendsto_nhds_unique ha (tendsto_const_nhds.congr' (he.mono fun _ h ↦ h.symm))
    | none =>
      simp only [factor,ite_eq_right l.ne] at hz
      refine ⟨Z,hZ,by simpa [norm,power,rate,l] using hz,fun hp ↦
        ⟨fun _ ↦ ?_,fun h ↦ (l.not_ge h.le).elim⟩⟩
      have h := remote hd hm hs ha hb l.ne hz hp
      refine ⟨h.2.1 l,?_⟩
      change Z ≤ lead n (-1) _
      rw [eq _ (sub_pos.mpr l),← neg_sub x t,neg_sq]
      exact h.1
  · subst x
    refine ⟨Z,hZ,?_,fun _ ↦ ⟨fun h ↦ (lt_irrefl _ h).elim,fun h ↦ (lt_irrefl _ h).elim⟩⟩
    simpa [norm,power,factor,rpow_neg_one,div_inv_eq_mul,mul_comm] using hz
  cases b with
  | some u =>
    have he : ∀ᶠ i in F, (q i).2.2 = u := hq.mono fun _ h ↦ h.2.2.2
    have hh := right_ratio n r hd hm hs ha he
    have h0 := ge_of_tendsto hh (b:=0) (hd.mono fun i h ↦
      div_nonneg (density_nonneg h _) (rpow_pos_of_pos h.1 _).le)
    refine ⟨_,h0,by simpa [norm,power,r,r.not_gt] using hh,fun _ ↦
      ⟨fun h ↦ (r.not_ge h.le).elim,fun _ ↦ ⟨?_,le_rfl⟩⟩⟩
    exact tendsto_nhds_unique hb (tendsto_const_nhds.congr' (he.mono fun _ h ↦ h.symm))
  | none =>
    simp only [factor,ite_eq_right r.ne'] at hz
    refine ⟨Z,hZ,by simpa [norm,power,rate,r,r.not_gt] using hz,fun hp ↦
      ⟨fun h ↦ (r.not_ge h.le).elim,fun _ ↦ ?_⟩⟩
    have h := remote hd hm hs ha hb r.ne' hz hp
    exact ⟨h.2.2 r,by change Z ≤ lead n (-1) _; rw [eq _ (sub_pos.mpr r)]; exact h.1⟩

private theorem central_limit {Z : ℝ}
    (hq : ∀ᶠ i in F, q i ∈ domain ∩ holds m none a b)
    (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (ha : Tendsto (fun i ↦ (q i).2.1) F (𝓝 A))
    (hb : Tendsto (fun i ↦ (q i).2.2) F (𝓝 B))
    (hz : Tendsto (fun i ↦ (q i).1.2 * density t (q i)) F (𝓝 Z))
    (hp : 0 < Z) :
    ∃ r, (m ≠ none → r = 0) ∧ Z ≤ density 0 ((r,1),A,B) := by
  let g := fun i ↦ ((q i).1.1 - t) / (q i).1.2
  let W := fun i ↦ ((g i,(1 : ℝ)),(q i).2)
  have hw : ∀ᶠ i in F, W i ∈ domain := hq.mono fun i hi ↦ ⟨one_pos,hi.1.2⟩
  have hz' : Tendsto (fun i ↦ density 0 (W i)) F (𝓝 Z) :=
    hz.congr' (hq.mono fun i hi ↦ (central hi.1 t).symm)
  obtain ⟨r,_,hr⟩ := extract (g:=g) (L:=L) (a:=-(33 / (Z / 2))) (b:=33 / (Z / 2)) (by
    filter_upwards [hw,hz'.eventually_const_le (half_lt_self hp)] with i hi h
    have h' := (bounded_point hi (half_pos hp) h).2
    rw [zero_sub,abs_neg] at h'
    exact abs_le.mp h')
  refine ⟨r,?_,?_⟩
  · intro h
    obtain ⟨c,rfl⟩ := Option.ne_none_iff_exists'.mp h
    have e : t = c := (allowed_closed (some c)).mem_of_tendsto hm (hq.mono fun _ hi ↦ hi.2.1.1)
    apply tendsto_nhds_unique hr
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hq] with i hi
    have hc : (q i).1.1 = c := hi.2.1.1
    simp [g,hc,e]
  have hz0 : ((r,1),A,B) ∈ domain :=
    ⟨one_pos,isClosed_Icc.mem_of_tendsto ha (hw.mono fun _ h ↦ h.2.1),
      isClosed_Icc.mem_of_tendsto hb (hw.mono fun _ h ↦ h.2.2)⟩
  have hlim : Tendsto (fun i ↦ ((0 : ℝ),W i)) F (𝓝[univ ×ˢ domain] (0,((r,1),A,B))) :=
    tendsto_nhdsWithin_iff.mpr ⟨tendsto_const_nhds.prodMk_nhds
      ((hr.prodMk_nhds tendsto_const_nhds).prodMk_nhds (ha.prodMk_nhds hb)),
      hw.mono fun _ h ↦ ⟨mem_univ _,h⟩⟩
  by_contra! hlt
  obtain ⟨y,hy,hy'⟩ := exists_between hlt
  obtain ⟨i,h₁,h₂⟩ := ((hz'.eventually (lt_mem_nhds hy')).and
    (hlim.eventually (density_usc (0,((r,1),A,B)) ⟨mem_univ _,hz0⟩ y hy))).exists
  exact h₁.not_ge (le_of_lt h₂)

/-- All eligible collapse exponents are nonnegative. -/
def Safe (x : Fin n → ℝ) (m a b : Option ℝ) :=
  ∀ t ∈ allowed m, 0 ≤ exponent x a b t

def like (x : Fin n → ℝ) (z : Chart) := ∏ j, density (x j) z

/-- Only observed levels can have a nonpositive exponent. -/
theorem observed (hn : 0 < n) {x : Fin n → ℝ} (he : exponent x a b t ≤ 0) :
    ∃ j, x j = t := by
  by_contra! h
  apply he.not_gt
  apply Finset.sum_pos _ (Finset.univ_nonempty_iff.mpr ⟨⟨0,hn⟩⟩)
  intro j _
  unfold power
  split
  · exact rate_pos _ _
  split
  · exact rate_pos _ _
  exact (h j (by linarith)).elim

private theorem escape {x : Fin n → ℝ} (hn : 0 < n) (h : Safe x m a b)
    (hq : ∀ᶠ i in F, q i ∈ domain ∩ holds m none a b)
    (hm : Tendsto (fun i ↦ (q i).1.1) F (𝓝 t))
    (hs : Tendsto (fun i ↦ (q i).1.2) F (𝓝 0))
    {c : ℝ} (hc : 0 < c) (hl : ∀ᶠ i in F, c ≤ like x (q i)) :
    ∃ z, Face x m a b t z ∧ exponent x a b t = 0 ∧
      ∀ y : ℝ, (∀ᶠ i in F, y ≤ like x (q i)) → y ≤ value x a b t z := by
  have ht := (allowed_closed m).mem_of_tendsto hm (hq.mono fun _ hi ↦ hi.2.1.1)
  obtain ⟨A,hA,ha⟩ := extract (g:=fun i ↦ (q i).2.1) (hq.mono fun _ hi ↦ hi.1.2.1)
  obtain ⟨B,hB,hb⟩ := extract (g:=fun i ↦ (q i).2.2) (hq.mono fun _ hi ↦ hi.1.2.2)
  choose Z hZ hz hf using fun j ↦ piece n (x j) hq hm hs ha hb
  have hp := tendsto_finsetProd (f:=fun j i ↦ norm n a b t (x j) (q i))
    Finset.univ (fun j _ ↦ hz j)
  have H := hp.mul (hs.rpow_const (.inr (h t ht)))
  have he : Tendsto (fun i ↦ like x (q i)) F
      (𝓝 ((∏ j, Z j) * (0 : ℝ) ^ exponent x a b t)) := by
    refine H.congr' ?_
    filter_upwards [hq] with i hi
    rw [prod_norm x a b t hi.1,div_mul_cancel₀ _ (rpow_pos_of_pos hi.1.1 _).ne']
    rfl
  have hh := ge_of_tendsto he hl
  have e : exponent x a b t = 0 := by
    by_contra hne
    rw [zero_rpow hne,mul_zero] at hh
    exact hc.not_ge hh
  rw [e,rpow_zero,mul_one] at he hh
  have hpos (j : Fin n) : 0 < Z j := by
    refine (hZ j).lt_of_ne fun h ↦ hc.not_ge ?_
    exact hh.trans_eq (Finset.prod_eq_zero (Finset.mem_univ j) h.symm)
  obtain ⟨k,hk⟩ := observed hn e.le
  have hk' := hz k
  simp only [norm,power,hk,lt_self_iff_false,ite_false,rpow_neg_one,div_inv_eq_mul] at hk'
  have hlim : Tendsto (fun i ↦ (q i).1.2 * density t (q i)) F (𝓝 (Z k)) := by
    simpa only [mul_comm] using hk'
  obtain ⟨r,hr,hr'⟩ := central_limit hq hm ha hb hlim (hpos k)
  let z : Chart := ((r,1),A,B)
  have hz' : z ∈ domain ∩ holds none none a b :=
    ⟨⟨one_pos,hA,hB⟩,⟨mem_univ _,mem_univ _⟩,
      (allowed_closed a).mem_of_tendsto ha (hq.mono fun _ hi ↦ hi.2.2.1),
      (allowed_closed b).mem_of_tendsto hb (hq.mono fun _ hi ↦ hi.2.2.2)⟩
  refine ⟨z,⟨ht,hr,rfl,hz',fun j hj ↦ ((hf j (hpos j)).1 hj).1,
    fun j hj ↦ ((hf j (hpos j)).2 hj).1⟩,e,fun y hy ↦
      (ge_of_tendsto he hy).trans (Finset.prod_le_prod₀ (fun j _ ↦ hZ j) ?_)⟩
  intro j _
  unfold coeff
  split
  · rename_i h
    exact ((hf j (hpos j)).1 h).2
  split
  · rename_i h
    exact ((hf j (hpos j)).2 h).2
  have h' : Z j = Z k := tendsto_nhds_unique (hz j)
    (by rw [show x j = x k by linarith]; exact hz k)
  exact h'.trans_le hr'


/-- If every exponent is nonnegative, any failure of attainment has a
finite supremum represented by one actual critical face. -/
theorem finite_escape (hn : 0 < n) (x : Fin n → ℝ)
    (ha : Valid a) (hb : Valid b) (h : Safe x m a b)
    (hno : ¬ ∃ z ∈ domain ∩ holds m none a b, IsMaxOn (like x) (domain ∩ holds m none a b) z) :
    ∃ t z, Face x m a b t z ∧ exponent x a b t = 0 ∧
      (∀ w ∈ domain ∩ holds m none a b, like x w < value x a b t z) ∧
      IsLUB (like x '' (domain ∩ holds m none a b)) (value x a b t z) := by
  classical
  let C := domain ∩ holds m none a b
  obtain ⟨w,hw,hwpos⟩ := free_scale_trial x m ha hb
  have improve (z : Chart) (hz : z ∈ C) : ∃ v ∈ C, like x z < like x v := by
    by_contra! he
    exact hno ⟨z,hz,isMaxOn_iff.mpr he⟩
  let R := like x '' C
  let : Nonempty R := ⟨⟨like x w,w,hw,rfl⟩⟩
  let l := Ultrafilter.of (atTop : Filter R)
  choose q hq he using fun i : R ↦ show ∃ z ∈ C, like x z = i.val from i.property
  have high (z : Chart) (hz : z ∈ C) : ∀ᶠ i in (l : Filter R), like x z < like x (q i) := by
    obtain ⟨v,hv,hgt⟩ := improve z hz
    apply Eventually.filter_mono (Ultrafilter.of_le _)
    filter_upwards [eventually_ge_atTop (⟨like x v,v,hv,rfl⟩ : R)] with i hi
    rw [he]
    exact hgt.trans_le hi
  have hs : Tendsto (fun i ↦ (q i).1.2) (l : Filter R) (𝓝 0) := by
    refine tendsto_order.mpr ⟨fun d hd ↦ Eventually.of_forall fun i ↦
      hd.trans (hq i).1.1,fun d hd ↦ ?_⟩
    obtain ⟨K,hk,hsub,hcover⟩ := level_box hn x hd hwpos
    by_cases hne : (K ∩ holds m none a b).Nonempty
    · obtain ⟨g,_,hg⟩ := exists_compact_rule (hk.inter_right (holds_closed m none a b)) hne
        (fun _ hi ↦ hsub hi.1) n
      have hmem : g x ∈ C := ⟨hsub (hg x).1.1,(hg x).1.2⟩
      filter_upwards [high w hw, high _ hmem] with i hi hgt
      exact lt_of_not_ge fun hge ↦ hgt.not_ge ((hg x).2
        ⟨hcover _ (hq i).1 hge hi.le,(hq i).2⟩)
    filter_upwards [high w hw] with i hi
    exact lt_of_not_ge fun hge ↦ hne ⟨_,hcover _ (hq i).1 hge hi.le,(hq i).2⟩
  obtain ⟨M,hM⟩ := center_bound hn x hwpos
  obtain ⟨t,_,hm⟩ := extract (g:=fun i ↦ (q i).1.1) (L:=l)
    ((high w hw).mono fun i hi ↦ hM _ (hq i).1 hi.le)
  obtain ⟨z,hf,heq,hub⟩ := escape hn h (Eventually.of_forall hq) hm hs hwpos
    ((high w hw).mono fun _ hi ↦ hi.le)
  have strict (v : Chart) (hv : v ∈ C) : like x v < value x a b t z := by
    obtain ⟨u,hu,hu'⟩ := improve v hv
    exact hu'.trans_le (hub _ ((high u hu).mono fun _ hi ↦ hi.le))
  refine ⟨t,z,hf,heq,strict,?_,?_⟩
  · rintro _ ⟨v,hv,rfl⟩
    exact (strict v hv).le
  intro c hc
  by_contra! hh
  obtain ⟨v,hv,_,hgt⟩ := sharp hf heq hh zero_lt_one
  exact hgt.not_ge (hc ⟨v,hv,rfl⟩)

/-- Exact boundedness criterion for arbitrary holds with free scale. -/
theorem bounded_iff (hn : 0 < n) (x : Fin n → ℝ) (ha : Valid a) (hb : Valid b) :
    BddAbove (like x '' (domain ∩ holds m none a b)) ↔ Safe x m a b := by
  constructor
  · rintro ⟨M,hM⟩ t ht
    by_contra! he
    obtain ⟨z,hz,hgt⟩ := unbounded_of_neg ht ha hb he M
    exact hgt.not_ge (hM ⟨z,hz,rfl⟩)
  intro h
  by_cases hm : ∃ z ∈ domain ∩ holds m none a b, IsMaxOn (like x) (domain ∩ holds m none a b) z
  · obtain ⟨z,_,hz⟩ := hm
    refine ⟨like x z,?_⟩
    rintro _ ⟨w,hw,rfl⟩
    exact hz hw
  obtain ⟨t,z,_,_,_,hl⟩ := finite_escape hn x ha hb h hm
  exact ⟨_,hl.1⟩

/-- One feasible witness must reach every critical height. Equality suffices. -/
theorem attainment_iff (hn : 0 < n) (x : Fin n → ℝ) (ha : Valid a) (hb : Valid b) :
    (∃ z ∈ domain ∩ holds m none a b, IsMaxOn (like x) (domain ∩ holds m none a b) z) ↔
      Safe x m a b ∧ ∃ w ∈ domain ∩ holds m none a b,
        ∀ t z, Face x m a b t z → exponent x a b t = 0 → value x a b t z ≤ like x w := by
  constructor
  · rintro ⟨w,hw,hm⟩
    refine ⟨(bounded_iff hn x ha hb).mp ⟨like x w,?_⟩,w,hw,fun t z hf he ↦ ?_⟩
    · rintro _ ⟨v,hv,rfl⟩
      exact hm hv
    by_contra! h
    obtain ⟨v,hv,_,hgt⟩ := sharp hf he h zero_lt_one
    exact hgt.not_ge (hm hv)
  rintro ⟨h,w,hw,hw'⟩
  by_contra hno
  obtain ⟨t,z,hf,he,hlt,_⟩ := finite_escape hn x ha hb h hno
  exact (hlt w hw).not_ge (hw' t z hf he)

/-- The same criterion for the extended log likelihood. -/
theorem log_attainment_iff (hn : 0 < n) (x : Fin n → ℝ) (ha : Valid a) (hb : Valid b) :
    (∃ z ∈ domain ∩ holds m none a b, IsMaxOn (fun q ↦ ∑ j, logE (x j) q)
      (domain ∩ holds m none a b) z) ↔
      Safe x m a b ∧ ∃ w ∈ domain ∩ holds m none a b,
        ∀ t z, Face x m a b t z → exponent x a b t = 0 → value x a b t z ≤ like x w := by
  rw [← attainment_iff hn x ha hb]
  exact exists_congr fun z ↦ and_congr_right fun hz ↦ max_log_iff inter_subset_left hz x

/- Two zeros and a one, with center held at zero. The held right shape
alone changes the exponent from negative to critical to positive. -/
private def sample : Fin 3 → ℝ := fun j ↦ if j = 2 then 1 else 0

example : exponent sample none (some (-1/2)) 0 = 0 := by
  norm_num [exponent,power,rate,sample,Fin.sum_univ_succ]

example : ¬ BddAbove
    (like sample '' (domain ∩ holds (some 0) none none (some (-1)))) := by
  rw [bounded_iff (by decide) _ (by norm_num [Valid]) (by norm_num [Valid])]
  intro h
  have he := h 0 rfl
  norm_num [exponent,power,rate,sample,Fin.sum_univ_succ] at he

example : ∃ z ∈ domain ∩ holds (some 0) none none (some (-1/4)),
    IsMaxOn (like sample) (domain ∩ holds (some 0) none none (some (-1/4))) z := by
  have ha : Valid none := by norm_num [Valid]
  have hb : Valid (some (-1/4)) := by norm_num [Valid]
  have he : 0 < exponent sample none (some (-1/4)) 0 := by
    norm_num [exponent,power,rate,sample,Fin.sum_univ_succ]
  obtain ⟨z,hz,_⟩ := free_scale_trial sample (some 0) ha hb
  refine (attainment_iff (by decide) sample ha hb).mpr ⟨?_,z,hz,?_⟩
  · intro t ht
    exact (show t = 0 from ht).symm ▸ he.le
  intro t w hf h
  have e : t = 0 := hf.center
  rw [e] at h
  exact (he.ne' h).elim

end Asymptotics.FKMLGlobal.Collapse
