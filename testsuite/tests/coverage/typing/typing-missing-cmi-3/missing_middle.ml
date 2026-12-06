type 'a u = 'a Missing_original.t
type _ g = G : int Missing_original.t g | H : string Missing_original.t g
type obj = < m : int Missing_original.t >
type 'a pv = [ `A of 'a Missing_original.t ]
type s = Missing_original.s
type rec_obj = < m : 'b. 'b * (< m : 'c. 'c * 'b Missing_original.t * 'r > as 'r) >
