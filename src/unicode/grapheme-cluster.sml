(* grapheme-cluster.sml
 *
 * Author: Byron Zhong (cs.uchicago.edu/~byronzhong)
 *
 * Implements Unicode Standard Annex #29 - Extended Grapheme Cluster Boundaries.
 * Some characters are composed of multiple unicode codepoints. For example,
 * the emoji "👨🏻‍❤️‍💋‍👨🏼" (Kiss: Man, Man, Light Skin Tone, Medium-Light Skin Tone) is
 * expressed using a whopping 10 unicode codepoints:
 *   -- U+1F468: Man (👨)
 *   -- U+1F3FB: Emoji Modifier Fitzpatrick Type-1-2 (🏻)
 *   -- U+200D: Zero Width Jointer
 *   -- U+2764 U+FE0F: Heavy Black Heart (❤️)
 *   -- U+200D: Zero Width Jointer
 *   -- U+1F48B: Kiss Mark (💋)
 *   -- U+200D: Zero Width Jointer
 *   -- U+1F468: Man (👨)
 *   -- U+1F3FC: Emoji Modifier Fitzpatrick Type-3 (🏼)
 * (Note that all codepoints in this emoji take more than a byte. Together, this
 * emoji takes 36 bytes using UTF-8 encoding.)
 * When displaying text containing such a character, it is easy to miscalculate
 * the column offset of the _displayed_ text. For example, for the following
 * invalid escape character "👨🏻‍❤️‍💋‍👨🏼\l", both MLton and SML/NJ report the error at
 * column 37.
 *
 * This module clusters the sequence of codepoints that are supposed to be one
 * "user-perceived character" into one unit, a grapheme. Fortunately, the
 * Unicode Consortium does publish an efficient clustering algorithm, which is
 * implemented here.
 *)
structure GraphemeCluster :> sig

  val fromString : string -> Grapheme.t list
  val fromWChars : UTF8.wchar list -> Grapheme.t list
  val fromSubstring : Substring.substring -> Grapheme.t list

end = struct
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

  structure UD = UnicodeData
  datatype grapheme = datatype UD.grapheme
  datatype indic = datatype UD.indic
  datatype width = datatype UD.width
  type wchar = UTF8.wchar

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

  fun toGrapheme str = Grapheme.fromUTF8Unchecked str

  fun dropWhile f [] = []
    | dropWhile f (x :: xs) = if f x then dropWhile f xs else x :: xs

  (* GB11: we are between a ZWJ and an extended Pictographic:
   *    ExtendedPictographic Extend* ZWJ . ExtendedPictographic
   *                                     ^
   * If we search forward and encounter any number of Extends and an
   * ExtendedPictographic, this is not a break. Otherwise, break here
   *)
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
   * number of RIs preceding me, do not break; otherwise, break.
   *)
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
   * If we find it, not break, otherwise, break.
   *)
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

  fun fromWChars chars = scan (chars, [], [])

  fun fromString string = fromWChars (UTF8.explode string)

  fun fromSubstring substring = fromString (Substring.string substring)

end
