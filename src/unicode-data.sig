(* unicode-data.sig
 * Author: Byron Zhong
 *
 * Interface for the generated tables for unicode data
 *)

signature UNICODE_DATA = sig

  (* See the following for detail:
   * https://unicode.org/reports/tr29/#Grapheme_Cluster_Break_Property_Values
   *)
  datatype kind
    = CR
    | LF
    | Control
    | Extend
    | ZWJ
    | RegionalIndicator
    | Prepend
    | SpacingMark
    | L
    | V
    | T
    | LV
    | LVT
    | Other

  (* See https://www.unicode.org/reports/tr11/ *)
  datatype width
    = A  (* Ambiguous *)
    | F  (* Fullwidth *)
    | H  (* Halfwidth *)
    | N  (* Neutral   *)
    | Na (* Narrow    *)
    | W  (* Wide      *)

  type wchar = UTF8.wchar

  val kindTbl : (wchar * wchar * kind) vector

  (* val widthTbl : (wchar * wchar * width) vector *)

end
