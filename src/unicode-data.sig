(* unicode-data.sig
 * Author: Byron Zhong
 *
 * Interface for the generated tables for unicode data
 *)

signature UNICODE_DATA = sig

  (* See the following for detail:
   * https://unicode.org/reports/tr29/#Grapheme_Cluster_Break_Property_Values
   *)
  datatype grapheme
    = CR                   (* U+000D *)
    | LF                   (* U+000A *)
    | Control              (* All control characters except CR LF ZWJ ZWNJ *)
    | Extend               (* Continuing characters *)
    | ZWJ                  (* U+200D *)
    | RegionalIndicator    (* U+1F1E6..U+1F1FF *)
    | Prepend              (* Prepended modifier (extended only) *)
    | SpacingMark          (* E.g., spacing vowel signs (extended only) *)
    | ExtendedPictographic (* Extended emojis *)
    | L                    (* Korean: Choseong *)
    | V                    (* Korean: Jungseong *)
    | T                    (* Korean: Jongseong *)
    | LV                   (* Korean: L followed by V *)
    | LVT                  (* Korean: L followed by V followed by T *)
    | Other                (* Everything else *)

  (* Indic Conjunct Break. See: https://www.unicode.org/reports/tr44/ *)
  datatype indic
    = InCBExtend
    | InCBConsonant
    | InCBLinker
    | InCBOther

  (* See https://www.unicode.org/reports/tr11/ *)
  datatype width
    = A  (* Ambiguous *)
    | F  (* Fullwidth *)
    | H  (* Halfwidth *)
    | N  (* Neutral   *)
    | Na (* Narrow    *)
    | W  (* Wide      *)

  type wchar = UTF8.wchar
    (* Type synonym for a wide char *)

  val graphemeTbl : (wchar * wchar * grapheme) vector
    (* An entry in this vector (left, right, kind) indicates that if a codepoint
     * c ∈ [left, right] (inclusive) then c has the kind [kind].
     *
     * The entries are disjoint and sorted. *)

  (* val widthTbl : (wchar * wchar * width) vector *)

end
