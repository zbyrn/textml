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

(* Unicode Standard Annex #29 - Extended Grapheme Cluster Boundaries. *)

structure Cluster :> sig

  val cluster: wchar list -> grapheme list

end = struct

  (* shorthands *)
  datatype grapheme = datatype UD.grapheme
  datatype indic = datatype UD.indic
  datatype width = datatype UD.width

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


  (* Main entry point for clustering *)
  fun cluster (chars: wchar list) : string list = scan (chars, [], [])

end (* structure Cluster *)

(******************************************************************************)
(*                                   WIDTH                                    *)
(******************************************************************************)
(* Here is a second piece of the puzzle. How many columns does one grapheme take
 * when displayed? Using a monospace font, there are only three possibilities:
 * 0, 1, or 2. *)

structure Width :> sig

  val width : grapheme -> int

end = struct

  fun category (w: wchar): UD.grapheme =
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

  val AmbiguousWidth = 1

  datatype triage
    = CRLF
        (* CR LF or CRLF has width of 1 *)
    | Emoji of wchar * wchar list
    | TextEmoji of wchar * wchar list
        (* Emoji rules:
         * 1. emojis with text variation followed by FE0F has width of 2.
         *    Otherwise if it has specified east asian width, use that.
         *    Otherwise 1
         * 2. Check if it has specific east asian width, if not, 2. *)
    | Quote of wchar * wchar list
        (* When 2018, 2019, 201C, 201D are followed
         *   by FE00, 1
         *   by FE01, 2 *)
    | Control
        (* Has width of 0 *)
    | Other of wchar * wchar list
        (* Check east asian width, default 1 *)

  fun triage ([]: wchar list) : triage = raise Fail "empty string"
    | triage ((char as (0wx2018 | 0wx2019 | 0wx201C | 0wx201D)) :: chars) =
        Quote (char, chars)
    | triage ((char as (0wx0a | 0wx0d)) :: chars) =
        CRLF
    | triage (c :: chars) =
        case category c
          of (UD.ExtendedPictographic | UD.RegionalIndicator) =>
               Emoji (c, chars)
           | UD.Control => Control
           | _ =>
               if UD.textStyleEmoji c then
                 TextEmoji (c, chars)
               else
                 Other (c, chars)

  (* val triage = fn c => *)
  (*  let val t = triage c *)
  (*  in *)
  (*   print ( *)
  (*      case t *)
  (*        of CRLF => "CRLF\n" *)
  (*         | Emoji _ => "Emoji\n" *)
  (*         | TextEmoji _ => "TextEmoji\n" *)
  (*         | Quote _ => "Quote\n" *)
  (*         | Control => "Control\n" *)
  (*         | Other _ => "Other\n"); *)
  (*   t *)
  (*  end *)

  fun eastAsian (c, neutralWidth) =
    case UD.eastAsianWidth c
      of UD.A => AmbiguousWidth
       | (UD.F | UD.W) => 2
       | (UD.H | UD.Na) => 1
       | UD.N => neutralWidth

  fun decide CRLF = 1
    | decide (Emoji (c, chars)) =
        if UD.textStyleEmoji c then
          (case chars
             of [] => eastAsian (c, 1)
              | 0wxFE0F :: _ => 2
              | 0wxFE0E :: _ => eastAsian (c, 1)
              | _ :: _ => 2)
        else
          eastAsian (c, 2)
    | decide (TextEmoji (c, chars)) =
        (case chars
           of [] => eastAsian (c, 1)
            | 0wxFE0F :: _ => 2
            | 0wxFE0E :: _ => eastAsian (c, 1)
            | _ :: _ => eastAsian (c, 2))
    | decide (Quote (_, chars)) =
        (case chars
           of 0wxFE01 :: _ => 2
            | _ => 1)
    | decide Control = 0
    | decide (Other (c, _)) = eastAsian (c, 1)

  fun width' (chars: wchar list) = decide (triage chars)
  fun width (g: grapheme) = width' (UTF8.explode g)

end (* structure Width *)

in (* local *)

(* Exported structure *)
structure Grapheme :> GRAPHEME = struct

  (* the type for a grapheme *)
  type t = grapheme

  (* A malformed grapheme *)
  exception Malformed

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

  fun kind (c: t) =
    case Width.width c
      of 0 => (case UTF8.explode c of [0w0] => Null | _ => Control)
       | w => Printable w

  val length = UTF8.size

  val width = Width.width

  fun totalWidth (graphemes: t list) : int =
    let fun sum ([], total) = total
          | sum (g :: gs, total) = sum (gs, width g + total)
    in  sum (graphemes, 0)
    end

  val get = nthWC

  fun nth (c, i) =
    case nthWC (c, i)
      of NONE => raise Subscript
       | SOME wc => wc

  (* FIXME *)
  fun tryAppend (c, mark) = c ^ UTF8.encode mark

  fun append (c, mark) = c ^ UTF8.encode mark

  fun combine (c, mark) = SOME (c ^ UTF8.encode mark)

  val parseUnicode = Cluster.cluster

  val parseUTF8 = parseUnicode o UTF8.explode

  val parseSubstring = parseUnicode o wcharsFromSubstring

  fun fromUnicode chars =
    case parseUnicode chars
      of [clus] => clus
       | _ => raise Malformed

  fun fromUTF8 s =
    case parseUTF8 s
      of [clus] => clus
       | _ => raise Malformed

  fun fromSubstring s =
    case parseSubstring s
      of [clus] => clus
       | _ => raise Malformed

  val fromCodePoint = UTF8.encode

  val fromAscii = fromCodePoint o UTF8.fromAscii

  val toUTF8 = Fn.id

  val compare = String.compare

  val unicodeWidth = totalWidth o parseUnicode
  val stringWidth = totalWidth o parseUTF8
  val substringWidth = totalWidth o parseSubstring

  val all = UTF8.all
  val exists = UTF8.exists
  val app = UTF8.app
  val fromCharUnchecked = UTF8.encode o UTF8.fromAscii
  val fromWCharUnchecked = UTF8.encode

  val equal = (op= : string * string -> bool)

end

end (* local *)
