open MenhirSdk.Cmly_api

module Make
    (G : GRAMMAR)
    (_ : Recover_attrib.S with module G = G)
    (_ : Synthesis.S with module G = G)
    (_ : Recovery.S with module G = G) :
sig
  val emit : Format.formatter -> unit
end
