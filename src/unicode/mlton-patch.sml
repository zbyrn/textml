(* mlton-patch.sml
 *
 * Author: Byron Zhong (cs.uchicago.edu/~byronzhong)
 *
 * MLton's SML/NJ lib is missing several functions. This file implements them.
 *)

structure List = struct
  open List

  fun revMap f l = let
    fun mapf (x::xs, ys) = mapf (xs, f x :: ys)
      | mapf ([], ys) = ys
    in
      mapf (l, [])
    end
end

structure UTF8 = struct
  open UTF8

  val getWCStrict = getu
end

structure Fn = struct
  fun id x = x
end
