module

public import Asymptotics.Families.RateupHyperProjection
import all Asymptotics.Families.RateupHyperProjection
public import Asymptotics.Families.RateupHyperMesh
import all Asymptotics.Families.RateupHyperMesh
import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.MeasureTheory.Measure.Prod

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.RateupHyperFan
open RateupHyperProjection

abbrev Index := Sum Bool ℤ
noncomputable def direction (q : ℕ) : Index → ℝ×ℝ
  | .inl false => (1,0)
  | .inl true => (-1,0)
  | .inr j => ((j:ℝ)/q,1)

noncomputable def len (A B : ℝ) (d : ℝ×ℝ) := sqrt (A*d.1^2+B*d.2^2)
noncomputable def dot (A B : ℝ) (d z : ℝ×ℝ) := A*d.1*z.1+B*d.2*z.2
noncomputable def unit (A B : ℝ) (q : ℕ) (i : Index) :=
  ((direction q i).1/len A B (direction q i),(direction q i).2/len A B (direction q i))

theorem direction_nonzero (q : ℕ) (i : Index) : direction q i≠0 := by
  rcases i with b|j
  · cases b <;> simp [direction]
  · simp [direction]

theorem len_pos {A B : ℝ} (hA : 0<A) (hB : 0<B) {d : ℝ×ℝ} (hd : d≠0) : 0<len A B d := by
  unfold len
  apply sqrt_pos_of_pos
  by_contra! h
  have h1 : d.1=0 := by
    by_contra hn
    exact (not_lt_of_ge h) (add_pos_of_pos_of_nonneg (mul_pos hA (sq_pos_of_ne_zero hn)) (by positivity))
  have h2 : d.2=0 := by
    by_contra hn
    exact (not_lt_of_ge h) (add_pos_of_nonneg_of_pos (by positivity) (mul_pos hB (sq_pos_of_ne_zero hn)))
  exact hd (Prod.ext h1 h2)

theorem unit_norm {A B : ℝ} (hA : 0<A) (hB : 0<B) (q : ℕ) (i : Index) :
    dot A B (unit A B q i) (unit A B q i)=1 := by
  have hl := len_pos hA hB (direction_nonzero q i)
  have hsq : len A B (direction q i)^2=A*(direction q i).1^2+B*(direction q i).2^2 := sq_sqrt (by positivity)
  unfold dot unit
  field_simp [hl.ne']
  nlinarith

theorem unit_injective {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q) :
    Function.Injective (unit A B q) := by
  intro i j h
  have hi := len_pos hA hB (direction_nonzero q i)
  have hj := len_pos hA hB (direction_nonzero q j)
  have h1 := congrArg Prod.fst h
  have h2 := congrArg Prod.snd h
  rcases i with a|a <;> rcases j with b|b
  · cases a <;> cases b <;> simp [unit,direction] at h1 ⊢
    · have hpos : 0<(len A B (1,0))⁻¹ := inv_pos.mpr (len_pos hA hB (by simp))
      have hneg : -1/len A B (-1,0)<0 := div_neg_of_neg_of_pos (by norm_num) (len_pos hA hB (by simp))
      linarith
    · have hpos : 0<(len A B (1,0))⁻¹ := inv_pos.mpr (len_pos hA hB (by simp))
      have hneg : -1/len A B (-1,0)<0 := div_neg_of_neg_of_pos (by norm_num) (len_pos hA hB (by simp))
      linarith
  · cases a <;> simp [unit,direction] at h2
    all_goals exact False.elim (hj.ne' h2.symm)
  · cases b <;> simp [unit,direction] at h2
    all_goals exact False.elim (hi.ne' h2)
  · change 1/len A B (direction q (.inr a))=1/len A B (direction q (.inr b)) at h2
    have he := inv_injective (by simpa [one_div] using h2)
    change ((a:ℝ)/q)/len A B (direction q (.inr a))=((b:ℝ)/q)/len A B (direction q (.inr b)) at h1
    rw [he] at h1
    have h' := (div_left_inj' hj.ne').mp h1
    have h'' := (div_left_inj' (show (q:ℝ)≠0 by positivity)).mp h'
    exact congrArg Sum.inr (by exact_mod_cast h'')

theorem ray_representation {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q)
    (h : ℝ×ℝ) : h∈HyperRationalMesh.raySet q ↔ ∃ i : Index,∃ t : ℝ, 0≤t ∧ h=t • unit A B q i := by
  constructor
  · intro hh
    have hex : ∃ i : Index,∃ t : ℝ, 0≤t ∧ h=t • direction q i := by
      rcases hh with hzero|⟨hv,j,hj⟩
      · rcases le_total 0 h.1 with hp|hn
        · exact ⟨.inl false,h.1,hp,Prod.ext (by simp [direction]) (by simpa [direction] using hzero)⟩
        · exact ⟨.inl true,-h.1,neg_nonneg.mpr hn,Prod.ext (by simp [direction]) (by simpa [direction] using hzero)⟩
      · refine ⟨.inr j,h.2,hv.le,Prod.ext ?_ (by simp [direction])⟩
        change h.1=h.2*((j:ℝ)/q)
        field_simp [show (q:ℝ)≠0 by positivity]
        nlinarith
    obtain ⟨i,t,ht,he⟩ := hex
    have hl := len_pos hA hB (direction_nonzero q i)
    refine ⟨i,t*len A B (direction q i),mul_nonneg ht hl.le,?_⟩
    rw [he]
    ext <;> simp [unit,smul_eq_mul,hl.ne'] <;> field_simp <;> ring
  · rintro ⟨i,t,ht,rfl⟩
    have hl := len_pos hA hB (direction_nonzero q i)
    cases i with
    | inl b =>
      left
      cases b <;> simp [unit,direction]
    | inr j =>
      by_cases hz : t=0
      · left; simp [hz]
      · right
        refine ⟨?_,j,?_⟩
        · change 0<t*(1/len A B (direction q (.inr j)))
          exact mul_pos (lt_of_le_of_ne ht (Ne.symm hz)) (one_div_pos.mpr hl)
        · change (q:ℝ)*(t*((j:ℝ)/q/len A B (direction q (.inr j))))=
            (j:ℝ)*(t*(1/len A B (direction q (.inr j))))
          field_simp [show (q:ℝ)≠0 by positivity,hl.ne']

theorem loss_ray {A B : ℝ} (hA : 0<A) (hB : 0<B) (q : ℕ) (i : Index) (z : ℝ×ℝ) (t : ℝ) :
    loss A B z (t • unit A B q i) =
      (t-dot A B (unit A B q i) z)^2+loss A B z 0-(dot A B (unit A B q i) z)^2 := by
  have hn := unit_norm hA hB q i
  unfold dot at hn
  unfold loss dot
  simp only [Prod.fst_zero,Prod.snd_zero,zero_sub,neg_sq,Prod.smul_fst,Prod.smul_snd,smul_eq_mul]
  nlinarith only [congrArg (fun x : ℝ ↦ x*t^2) hn]

noncomputable def candidate (A B : ℝ) (q : ℕ) (z : ℝ×ℝ) (i : Index) :=
  (max 0 (dot A B (unit A B q i) z)) • unit A B q i

theorem candidate_min {A B : ℝ} (hA : 0<A) (hB : 0<B) (q : ℕ) (i : Index) (z : ℝ×ℝ) :
    ∀ t≥0, loss A B z (candidate A B q z i)≤loss A B z (t • unit A B q i) ∧
      (loss A B z (candidate A B q z i)=loss A B z (t • unit A B q i) →
        t=max 0 (dot A B (unit A B q i) z)) := by
  intro t ht
  let d := dot A B (unit A B q i) z
  unfold candidate
  rw [loss_ray hA hB,loss_ray hA hB]
  change (max 0 d-d)^2+loss A B z 0-d^2≤(t-d)^2+loss A B z 0-d^2 ∧
    ((max 0 d-d)^2+loss A B z 0-d^2=(t-d)^2+loss A B z 0-d^2 → t=max 0 d)
  rcases le_total 0 d with hp|hn
  · rw [max_eq_right hp]
    constructor
    · nlinarith [sq_nonneg (t-d)]
    · intro he
      nlinarith [sq_nonneg (t-d)]
  · rw [max_eq_left hn]
    constructor
    · nlinarith [mul_nonneg ht (show 0≤t-2*d by linarith)]
    · intro he
      by_contra hne
      have ht' : 0<t := lt_of_le_of_ne ht (Ne.symm hne)
      nlinarith [mul_pos ht' (show 0<t-2*d by linarith)]

theorem linear_zero_null {U V : ℝ≥0} (hU : U≠0) (hV : V≠0) {a b : ℝ}
    (hne : a≠0 ∨ b≠0) :
    ((gaussianReal 0 U).prod (gaussianReal 0 V)) {z : ℝ×ℝ | a*z.1+b*z.2=0}=0 := by
  have hmeas : MeasurableSet {z : ℝ×ℝ | a*z.1+b*z.2=0} :=
    (isClosed_eq (by fun_prop : Continuous (fun z : ℝ×ℝ ↦ a*z.1+b*z.2)) continuous_const).measurableSet
  by_cases hb : b=0
  · have ha : a≠0 := hne.resolve_right (not_not.mpr hb)
    have he : {z : ℝ×ℝ | a*z.1+b*z.2=0} = ({0}:Set ℝ) ×ˢ (univ:Set ℝ) := by
      ext z
      simp [hb,ha]
    rw [he,Measure.prod_prod]
    have hh : gaussianReal 0 U {0}=0 := gaussianReal_absolutelyContinuous 0 hU (by simp)
    simp [hh]
  · rw [Measure.prod_apply hmeas]
    have he (x : ℝ) : Prod.mk x ⁻¹' {z : ℝ×ℝ | a*z.1+b*z.2=0}={-a*x/b} := by
      ext y
      simp only [mem_preimage,mem_setOf_eq,mem_singleton_iff]
      rw [eq_div_iff hb]
      constructor <;> intro h <;> nlinarith
    simp_rw [he]
    have hh (x : ℝ) : gaussianReal 0 V {-a*x/b}=0 :=
      gaussianReal_absolutelyContinuous 0 hV (by simp)
    simp_rw [hh]
    simp

theorem dot_tie_null {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q)
    {U V : ℝ≥0} (hU : U≠0) (hV : V≠0) (i j : Index) (hij : i≠j) :
    ((gaussianReal 0 U).prod (gaussianReal 0 V))
      {z | dot A B (unit A B q i) z=dot A B (unit A B q j) z}=0 := by
  let d := unit A B q i
  let e := unit A B q j
  have hne : A*(d.1-e.1)≠0 ∨ B*(d.2-e.2)≠0 := by
    by_contra! H
    have h1 : d.1=e.1 := sub_eq_zero.mp ((mul_eq_zero.mp H.1).resolve_left hA.ne')
    have h2 : d.2=e.2 := sub_eq_zero.mp ((mul_eq_zero.mp H.2).resolve_left hB.ne')
    exact hij ((unit_injective hA hB hq) (Prod.ext h1 h2))
  have he : {z | dot A B (unit A B q i) z=dot A B (unit A B q j) z} =
      {z : ℝ×ℝ | A*(d.1-e.1)*z.1+B*(d.2-e.2)*z.2=0} := by
    ext z
    dsimp [dot,d,e]
    constructor <;> intro h <;> linarith
  rw [he]
  exact linear_zero_null hU hV hne

theorem min_is_candidate {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q)
    (z x : ℝ×ℝ) (hx : x∈HyperRationalMesh.raySet q)
    (hmin : ∀ y∈HyperRationalMesh.raySet q,loss A B z x≤loss A B z y) :
    ∃ i : Index,x=candidate A B q z i := by
  obtain ⟨i,t,ht,rfl⟩ := (ray_representation hA hB hq x).mp hx
  have hc : candidate A B q z i∈HyperRationalMesh.raySet q :=
    (ray_representation hA hB hq _).mpr ⟨i,_,le_max_left _ _,rfl⟩
  have H := candidate_min hA hB q i z t ht
  exact ⟨i,by rw [H.2 (le_antisymm H.1 (hmin _ hc))]; rfl⟩

theorem candidate_loss {A B : ℝ} (hA : 0<A) (hB : 0<B) (q : ℕ) (z : ℝ×ℝ) (i : Index) :
    loss A B z (candidate A B q z i) =
      loss A B z 0-(max 0 (dot A B (unit A B q i) z))^2 := by
  unfold candidate
  rw [loss_ray hA hB]
  rcases le_total 0 (dot A B (unit A B q i) z) with h|h
  · rw [max_eq_right h]; ring
  · rw [max_eq_left h]; ring

/-- Off a countable set of tie lines, the weighted fan projection is
unique, even though the fan is not convex. -/
theorem unique_fan_ae {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q)
    {U V : ℝ≥0} (hU : U≠0) (hV : V≠0) :
    ∀ᵐ z ∂((gaussianReal 0 U).prod (gaussianReal 0 V)),
      ∀ x y : ℝ×ℝ, x∈HyperRationalMesh.raySet q → y∈HyperRationalMesh.raySet q →
      (∀ t∈HyperRationalMesh.raySet q,loss A B z x≤loss A B z t) →
      (∀ t∈HyperRationalMesh.raySet q,loss A B z y≤loss A B z t) → x=y := by
  have hnot : ∀ᵐ z ∂((gaussianReal 0 U).prod (gaussianReal 0 V)),
      ∀ i j : Index,i≠j → dot A B (unit A B q i) z≠dot A B (unit A B q j) z := by
    rw [ae_all_iff]
    intro i
    rw [ae_all_iff]
    intro j
    by_cases h : i=j
    · exact ae_of_all _ fun _ hn ↦ False.elim (hn h)
    · rw [ae_iff]
      simpa [h] using dot_tie_null hA hB hq hU hV i j h
  filter_upwards [hnot] with z hz x y hx hy hxmin hymin
  obtain ⟨i,hi⟩ := min_is_candidate hA hB hq z x hx hxmin
  obtain ⟨j,hj⟩ := min_is_candidate hA hB hq z y hy hymin
  have he := le_antisymm (hxmin y hy) (hymin x hx)
  rw [hi,hj,candidate_loss hA hB,candidate_loss hA hB] at he
  let a := max 0 (dot A B (unit A B q i) z)
  let b := max 0 (dot A B (unit A B q j) z)
  have ha : 0≤a := le_max_left _ _
  have hb : 0≤b := le_max_left _ _
  have hab : a=b := by
    change loss A B z 0-a^2=loss A B z 0-b^2 at he
    nlinarith [sq_nonneg (a-b),mul_nonneg ha hb]
  by_cases hzero : a=0
  · rw [hi,hj]
    change a • unit A B q i=b • unit A B q j
    rw [← hab,hzero,zero_smul,zero_smul]
  · have ha' : 0<a := lt_of_le_of_ne ha (Ne.symm hzero)
    have hb' : 0<b := hab ▸ ha'
    have hda : a=dot A B (unit A B q i) z := max_eq_right (by by_contra! h; exact hzero (max_eq_left h.le))
    have hdb : b=dot A B (unit A B q j) z := max_eq_right (by by_contra! h; exact hb'.ne' (max_eq_left h.le))
    have hij : i=j := by
      by_contra hn
      exact hz i j hn (hda.symm.trans (hab.trans hdb))
    rw [hi,hj,hij]

theorem candidate_continuous (A B : ℝ) (q : ℕ) (i : Index) :
    Continuous (fun z : ℝ×ℝ ↦ candidate A B q z i) := by
  unfold candidate dot
  fun_prop

/-- A Borel selector of the global fan projection: enumerate the
countably many ray projections and break ties by first index. -/
theorem measurable_fan_projection {A B : ℝ} (hA : 0<A) (hB : 0<B) {q : ℕ} (hq : 0<q) :
    ∃ b : (ℝ×ℝ)→(ℝ×ℝ), Measurable b ∧ ∀ z,
      b z∈HyperRationalMesh.raySet q ∧
      ∀ h∈HyperRationalMesh.raySet q,loss A B z (b z)≤loss A B z h := by
  classical
  let idx (n : ℕ) : Index := (Encodable.decode n).getD (.inl false)
  have hsurj : Function.Surjective idx := by
    intro i
    refine ⟨Encodable.encode i,?_⟩
    change (Encodable.decode (Encodable.encode i)).getD (.inl false)=i
    rw [Encodable.encodek]; rfl
  let f (n : ℕ) (z : ℝ×ℝ) := candidate A B q z (idx n)
  have hf (n : ℕ) : Continuous (f n) := candidate_continuous _ _ _ _
  have hmem (n : ℕ) (z : ℝ×ℝ) : f n z∈HyperRationalMesh.raySet q :=
    (ray_representation hA hB hq _).mpr ⟨idx n,_,le_max_left _ _,rfl⟩
  let G (n : ℕ) := {z : ℝ×ℝ | ∀ y∈HyperRationalMesh.raySet q,loss A B z (f n z)≤loss A B z y}
  have hG (n : ℕ) : IsClosed (G n) := by
    have he : G n=⋂ y : HyperRationalMesh.raySet q,{z | loss A B z (f n z)≤loss A B z y} := by
      ext z
      simp only [G,mem_iInter,mem_setOf_eq,Subtype.forall]
    rw [he]
    exact isClosed_iInter fun y ↦ isClosed_le ((loss_continuous A B).comp (continuous_id.prodMk (hf n)))
      ((loss_continuous A B).comp (continuous_id.prodMk continuous_const))
  have hex (z : ℝ×ℝ) : ∃ n,z∈G n := by
    obtain ⟨x,hx,hmin⟩ := exists_projection (HyperRationalMesh.raySet_closed q) (Or.inl rfl) hA hB z
    obtain ⟨i,hi⟩ := min_is_candidate hA hB hq z x hx hmin
    obtain ⟨n,hn⟩ := hsurj i
    refine ⟨n,fun y hy ↦ ?_⟩
    change loss A B z (candidate A B q z (idx n))≤_
    rw [hn,← hi]
    exact hmin y hy
  let k (z : ℝ×ℝ) := Nat.find (hex z)
  have hk (n : ℕ) : MeasurableSet (k ⁻¹' {n}) := by
    have he : k ⁻¹' {n}=G n∩⋂ i : Fin n,(G i)ᶜ := by
      ext z
      simp only [mem_preimage,mem_singleton_iff,mem_inter_iff,mem_iInter,mem_compl_iff]
      constructor
      · intro h
        refine ⟨h ▸ Nat.find_spec (hex z),fun i hn ↦ ?_⟩
        have hh : k z≤(i:ℕ) := Nat.find_min' (hex z) hn
        rw [h] at hh
        exact (not_le_of_gt i.isLt) hh
      · rintro ⟨hn,hprev⟩
        have hl := Nat.find_min' (hex z) hn
        refine le_antisymm hl ?_
        by_contra! hlt
        exact hprev ⟨k z,hlt⟩ (Nat.find_spec (hex z))
    rw [he]
    exact (hG n).measurableSet.inter (MeasurableSet.iInter fun i ↦ (hG i).measurableSet.compl)
  let b (z : ℝ×ℝ) := f (k z) z
  refine ⟨b,?_,fun z ↦ ⟨hmem _ _,Nat.find_spec (hex z)⟩⟩
  intro S hS
  have he : b ⁻¹' S=⋃ n : ℕ,k ⁻¹' {n} ∩ (f n) ⁻¹' S := by
    ext z
    simp only [mem_preimage,mem_iUnion,mem_inter_iff,mem_singleton_iff,b]
    exact ⟨fun hz ↦ ⟨k z,rfl,hz⟩,fun ⟨n,hn,hz⟩ ↦ hn.symm ▸ hz⟩
  rw [he]
  exact MeasurableSet.iUnion fun n ↦ (hk n).inter ((hf n).measurable hS)

end Asymptotics.RateupHyperFan
end
