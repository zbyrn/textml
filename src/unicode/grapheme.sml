(* grapheme.sml
 *
 * Author: Byron Zhong (cs.uchicago.edu/~byronzhong)
 *
 * Internally, a grapheme cluster is simply a UTF-8-encoded string. This is the
 * most space efficient way of representing unicode codepoints, and reparsing a
 * UTF-8 string is very quick.
 *)

local

structure UD = UnicodeData
structure SS = Substring

type wchar = UTF8.wchar


(******************************************************************************)
(*                                  UTILITY                                   *)
(******************************************************************************)

(* Get a list of wchars from a substring *)
fun wcharsFromSubstring (substring: SS.substring): wchar list =
  let val getwc = UTF8.getWCStrict SS.getc
      fun loop (NONE, chars) = rev chars
        | loop (SOME (char, rest), chars) =
            loop (getwc rest, char :: chars)
  in  loop (getwc substring, [])
  end

(* Return the the first element for which `f` returns false and the rest of the
 * list *)
fun dropWhile (f: 'a -> bool) ([]: 'a list) : 'a list = []
  | dropWhile f (x :: xs) = if f x then dropWhile f xs else x :: xs

(* The implementation of a grapheme is a UTF-8-encoded string *)
type grapheme = string
fun toGrapheme (str: string): grapheme = str

(******************************************************************************)
(*                                 CLUSTERING                                 *)
(******************************************************************************)

local (* clustering *)

(* shorthands *)
datatype grapheme = datatype UD.grapheme
datatype indic = datatype UD.indic
datatype width = datatype UD.width

(* Unicode Standard Annex #29 - Extended Grapheme Cluster Boundaries. *)
datatype decision
  = NotBreak
      (* definitely not a break *)
  | Break
      (* definitely a break *)
  | InCbConsonant
      (* a break unless preceded by:
       * -- InCB=Consonant, followed by
       * -- a cluster that has 0 or more InCB=Extend and 1 or more InCb=Linker
       *    in any order *)
  | Regional
      (* a break if preceded by an even number of RIs (regional indicators) *)
  | Emoji
      (* a break if precided by emoji base and (Extend)+ *)

fun decide ((prevg, previ), (afterg, afteri)) =
  case ((prevg, afterg), (previ, afteri))
    of ((CR, LF), _) => NotBreak                               (* GB3  *)
     | (((Control | CR | LF), _), _) => Break                  (* GB4  *)
     | ((_, (Control | CR | LF)), _) => Break                  (* GB5  *)
     | ((L, (L | V | LV | LVT)), _) => NotBreak                (* GB6  *)
     | (((LV | V), (V | T)), _) => NotBreak                    (* GB7  *)
     | (((LVT | T), T), _) => NotBreak                         (* GB8  *)
     | ((_, (Extend | ZWJ)), _) => NotBreak                    (* GB9  *)
     | ((_, SpacingMark), _) => NotBreak                       (* GB9a *)
     | ((Prepend, _), _) => NotBreak                           (* GB9b *)
     | (_, (_, InCBConsonant)) => InCbConsonant                (* GB9c *)
     | ((ZWJ, ExtendedPictographic), _) => Emoji               (* GB11 *)
     | ((RegionalIndicator, RegionalIndicator), _) => Regional (* GB12,GB13 *)
     | _ => Break                                              (* GB999 *)

fun category (w: wchar): grapheme * indic =
  if w <= 0wx7e then
    (* Special-case for ascii as an optimization. *)
    if w >= 0wx20 then
      (* normal letters *)
      (Other, InCBOther)
    else if w = 0wx0a (* \n *) then
      (LF, InCBOther)
    else if w = 0wx0d (* \r *) then
      (CR, InCBOther)
    else
      (Control, InCBOther)
  else
    (UD.grapheme w, UD.indic w)

(* GB11: we are between a ZWJ and an extended Pictographic:
 *    ExtendedPictographic Extend* ZWJ . ExtendedPictographic
 *                                     ^
 * If we search forward and encounter any number of Extends and an
 * ExtendedPictographic, this is not a break. Otherwise, break here. *)
fun checkEmoji [] = Break
  | checkEmoji ((_, (ZWJ, _))::seen) =
      let fun isExtend (_, (Extend, _)) = true
            | isExtend _ = false
      in  case dropWhile isExtend seen
            of [] => Break
             | (_, (ExtendedPictographic, _))::_ => NotBreak
             | _::_ => Break
      end
  | checkEmoji ((_, (_, _))::seen) = raise Fail "impossible"

(* GB12/13: RegionalIndicators come in pairs, so if there are an odd
 * number of RIs preceding me, do not break; otherwise, break. *)
fun checkRIs [] = Break
  | checkRIs seen =
      let fun count ([], c) = c
            | count ((_, (RegionalIndicator, _))::seen, c) =
                count (seen, c + 1)
            | count (_::seen, c) = c
          val nRIs = count (seen, 0)
      in  if nRIs mod 2 <> 0 then
            NotBreak
          else
            Break
      end

(* GB11: We are looking the following pattern:
 *   Consonant [a cluster of Extends and Linkers with at least one Linker].
 * If we find it, not break, otherwise, break. *)
fun checkCbConsonent [] = Break
  | checkCbConsonent seen =
      let fun scan ([], _) = Break
            | scan ((_, (_, InCBExtend))::seen, seenLinker) =
                scan (seen, seenLinker)
            | scan ((_, (_, InCBLinker))::seen, _) =
                scan (seen, true)
            | scan ((_, (_, InCBConsonant))::_, seenLinker) =
                if seenLinker then NotBreak else Break
            (* | scan (_::_, _) = Break *)
            | scan ((_, (_, InCBOther))::_, seenLinker) = Break
      in  scan (seen, false)
      end

(* Perform a linear-ish scan of the character list.
 * -- seen: characters that are not clustered yet in reverse order. These
 *    characters may be scanned to determine break points.
 * -- clusters: clusters that are found in reverse order. Found clusters are
 *    not revisited *)
fun scan ([], [], clusters: string list) =
      List.revMap toGrapheme clusters
  | scan ([], seen, clusters) = (* GB2 *)
      let val str = UTF8.implode (List.revMap #1 seen)
      in  List.revMap toGrapheme (str :: clusters)
      end
  | scan (char :: chars, [], clusters) = (* GB1 *)
      break (char, category char, chars, [], clusters)
  | scan (char :: chars, seen as (lastchar, lastcat) :: _, clusters) =
      let val cat = category char
      in  case decide (lastcat, cat)
            of Break =>
                 break (char, cat, chars, seen, clusters)
             | NotBreak =>
                 notbreak (char, cat, chars, seen, clusters)
             | Emoji =>
                 (case checkEmoji seen
                    of Break => break (char, cat, chars, seen, clusters)
                     | NotBreak => notbreak (char, cat, chars, seen, clusters)
                     | _ => raise Fail "impossible")
             | Regional =>
                 (case checkRIs seen
                    of Break => break (char, cat, chars, seen, clusters)
                     | NotBreak => notbreak (char, cat, chars, seen, clusters)
                     | _ => raise Fail "impossible")
             | InCbConsonent =>
                 (case checkCbConsonent seen
                    of Break => break (char, cat, chars, seen, clusters)
                     | NotBreak => notbreak (char, cat, chars, seen, clusters)
                     | _ => raise Fail "impossible")
      end
and break (char, cat, chars, [], clusters) =
      scan (chars, [(char, cat)], clusters)
  | break (char, cat, chars, seen, clusters) =
      let val str = UTF8.implode (List.revMap #1 seen)
      in  scan (chars, [(char, cat)], str :: clusters)
      end
and notbreak (char, cat, chars, seen, clusters) =
      scan (chars, (char, cat) :: seen, clusters)

in (* clustering local *)

(* Main entry point for clustering *)
fun cluster (chars: wchar list) : string list = scan (chars, [], [])

end (* clustering local *)

fun graphemecat (w: wchar): UD.grapheme =
  if w <= 0wx7e then
    (* Special-case for ascii as an optimization. *)
    if w >= 0wx20 then
      (* normal letters *)
      UD.Other
    else if w = 0wx0a (* \n *) then
      UD.LF
    else if w = 0wx0d (* \r *) then
      UD.CR
    else
      UD.Control
  else
    UD.grapheme w

in (* local *)

(* Exported structure *)
structure Grapheme :> GRAPHEME = struct

  (* the type for a grapheme *)
  type t = grapheme

  (* A malformed grapheme *)
  exception Malformed of string

  (* The composition of a grapheme *)
  datatype kind
    = Printable of int | Control | Null

  fun nthWC (s: t, i: int) : wchar option =
    let val get = UTF8.getu SS.getc
        fun go (ss, i) =
          case get ss
            of NONE => NONE
             | SOME (wc, ss) =>
                 if i <= 0 then SOME wc else go (ss, i - 1)
    in  go (Substring.full s, i)
    end

  val toUnicode = UTF8.explode

  (* UTF8.encode call is probably not necessary *)
  val zero = UTF8.encode (UTF8.fromAscii (chr 0))

  (* For now, core is just the first character *)
  fun core c = valOf (nthWC (c, 0))

  (* For now, comb is just remaining characters *)
  fun comb c = List.tl (UTF8.explode c)

  fun kindOfC (c: UTF8.wchar) =
    case graphemecat c
      of (UD.CR | UD.LF | UD.Control) =>
           if c = 0w0 then Null else Control
       | _ =>
           case UD.eastAsianWidth c
             of (UD.N | UD.Na | UD.H | UD.A) => Printable 1
              | _ => Printable 2

  fun kind (c: t) = kindOfC (core c)

  fun isPrintable (c: UTF8.wchar) =
    case kindOfC c
      of Printable _ => true
       | _ => false

  fun isPrintableCore (c: UTF8.wchar) =
    case kindOfC c
      of Printable w => w > 0
       | _ => false

  fun isCombiningChar (c: UTF8.wchar) =
    case kindOfC c
      of Printable w => w = 0
       | _ => false

  val length = UTF8.size

  val width = WcWidth.width o core

  val get = nthWC

  fun nth (c, i) =
    case nthWC (c, i)
      of NONE => raise Subscript
       | SOME wc => wc

  fun tryAppend (c, mark) =
    case kindOfC mark
      of Printable 0 => c ^ UTF8.encode mark
       | _ => c

  fun append (c, mark) =
    case kindOfC mark
      of Printable 0 => c ^ UTF8.encode mark
       | _ => raise Malformed (c ^ UTF8.encode mark)

  fun combine (c, mark) =
    case kindOfC mark
      of Printable 0 => SOME (c ^ UTF8.encode mark)
       | _ => NONE

  fun firstCore' trim chars : (kind * UTF8.wchar) option * UTF8.wchar list =
    let fun go [] = (NONE, [])
          | go (char :: chars) =
              case kindOfC char
                of k as Printable w =>
                     if w > 0 then (SOME (k, char), chars) else go chars
                 | Control => (SOME (Control, char), chars)
                 | Null  => (SOME (Null, char), chars)
    in  case chars
          of [] => (NONE, [])
           | char :: _ =>
               if not trim andalso isCombiningChar char then
                 (NONE, chars)
               else
                 go chars
    end

  val firstCore = firstCore' false

  fun subsequent [] = ([], [])
    | subsequent (char :: chars) =
        case kindOfC char
          of Printable w =>
               if w > 0 then
                 ([], chars)
               else
                 let val (seq, remain) = subsequent chars
                 in  (char :: seq, remain)
                 end
           | _ => ([], chars)

  fun fromWChars' trim indv chars =
    case chars
      of [] => (NONE, [])
       | char :: tl =>
           case firstCore' trim chars
             of (NONE, _) =>
                  if indv then
                    (SOME (UTF8.encode char), tl)
                  else
                    (NONE, chars)
              | (SOME (Printable _, char), tl) =>
                  let val (combined, tl) = subsequent tl
                  in  (SOME (UTF8.implode (char :: combined)), tl)
                  end
              | (SOME (Null, char), tl) =>
                  (SOME (UTF8.encode char), tl)
              | (SOME (Other, char), tl) =>
                  (SOME (UTF8.encode char), tl)

  val fromUnicode = cluster

  val fromUTF8 = fromUnicode o UTF8.explode

  val fromCodePoint = UTF8.encode

  val fromAscii = fromCodePoint o UTF8.fromAscii

  val fromSubstring = fromUnicode o wcharsFromSubstring

  val toUTF8 = Fn.id

  val compare = String.compare

  fun compareCore (c1, c2) =
    let val core1 = core c1
        val core2 = core c2
    in  Word.compare (core1, core2)
    end

  val all = UTF8.all
  val exists = UTF8.exists
  val app = UTF8.app
  val fromCharUnchecked = UTF8.encode o UTF8.fromAscii
  val fromWCharUnchecked = UTF8.encode

  val equal = (op= : string * string -> bool)
  fun equalCore (s1, s2) = core s1 = core s2

end

end (* local *)
