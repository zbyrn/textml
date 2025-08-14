(* test.sig
 *
 * A unit test.
 *)
signature UNIT_TEST = sig

  type result = { pass: int, fail: int }

  val name : string
    (* The name of this test *)

  val run : unit -> result
    (* Result *)

end
