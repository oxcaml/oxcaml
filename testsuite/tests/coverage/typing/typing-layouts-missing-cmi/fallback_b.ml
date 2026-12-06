type alias = Fallback_a.t
type wrap = { w : Fallback_a.t } [@@unboxed]
type ub1 = #{ q : Fallback_a.t }
type mixed = { m : Fallback_a.pair; n : string }
type ubox = #{ u : Fallback_a.pair }
type mixed2 = { m2 : ubox; n2 : string }
type 'a ub2 = #{ x2 : 'a; y2 : float# } constraint 'a = int
type mixed4 = { m4 : Fallback_a.t ub2; n4 : string }
