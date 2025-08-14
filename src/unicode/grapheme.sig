(* grapheme.sig
 *
 * Author: Byron Zhong (cs.uchicago.edu/~byronzhong)
 *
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
 * column 37, which is wrong at the unicode level and also at the grapheme
 * level.
 *
 * This module clusters the sequence of codepoints that are supposed to be one
 * "user-perceived character" into one unit, a grapheme. Fortunately, the
 * Unicode Consortium does publish an efficient clustering algorithm, which is
 * implemented here (Unicode Standard Annex #29).
 *)

signature GRAPHEME = sig

  type t
    (* The type for a grapheme.
     *
     * A value of type t can be thought of as:
     *   type t = { core : wchar, combiningCharacters: wchar list }.
     * For some types of grapheme, in particular Korean and Indic characters,
     * the distinction is not as clear.
     *)

  exception Malformed
    (* A malformed grapheme *)

  datatype kind
    = Printable of int (* a normal printable character of a given width *)
    | Control          (* an unprintable character *)
    | Null             (* U+0000 *)

  val toUnicode : t -> UTF8.wchar list
    (* The code points of a grapheme *)

  val toUTF8 : t -> string
    (* The UTF8-encoded string of a grapheme *)

  val core : t -> UTF8.wchar
    (* The core part of a grapheme. This is a heuristic as the standard does not
     * define what is a "core" in a grapheme cluster. *)

  val comb : t -> UTF8.wchar list
    (* The combining characters of a grapheme. This is a heuristic. *)

  val parseUTF8 : string -> t list
    (* `parseUTF8 str` returns grapheme clusters from a UTF8-encoded `str`. *)

  val parseUnicode : UTF8.wchar list -> t list
    (* Returns grapheme clusters for a list of unicode codepoints. *)

  val parseSubstring : Substring.substring -> t list
    (* Returns grapheme clusters for a substring. *)

  val fromUTF8 : string -> t
    (* `fromUTF8' str` asserts that there is only one grapheme in the string *)

  val fromAscii : char -> t
    (* Returns a grapheme where the core is `char` *)

  val fromCodePoint : UTF8.wchar -> t
    (* Returns a grapheme where the core is `wchar` *)

  val fromUnicode : UTF8.wchar list -> t
    (* Returns a grapheme cluster for a list of unicode codepoints. If the
     * supplied codepoints form more than one clusters, throws `Malformed` *)

  val fromSubstring : Substring.substring -> t
    (* Returns a grapheme cluster for a substring. Throws `Malformed` if there
     * are more than one grapheme *)

  val zero : t
    (* U+0000 *)

  val kind : t -> kind
    (* The kind of a grapheme *)

  val length : t -> int
    (* Returns the number of characters *)

  val width : t -> int
    (* Returns the display width *)

  val stringWidth : string -> int
    (* Returns total display width of a string *)

  val substringWidth : Substring.substring -> int
    (* Returns total display width of a substring *)

  val unicodeWidth : UTF8.wchar list -> int
    (* Returns total display width of a list of Unicode code points *)

  val nth : t * int -> UTF8.wchar
    (* `nth (c, i)` returns the i-th character of c. Throws Subscript if out of
     * range. *)

  val get : t * int -> UTF8.wchar option
    (* `nth (c, i)` returns the i-th character of c if within range. *)

  val append : t * UTF8.wchar -> t
    (* `append (c, m)` appends the combining character `m` to `c`. If append `m`
     * causes the grapheme cluster to break up, it throws `Malformed`.*)

  val combine : t * UTF8.wchar -> t option
    (* `combine (c, m)` tries to append `m` to `c` and returns SOME of combined
     * char if `m` can be combined. *)

  val equal : t * t -> bool
    (* Check if the grapheme clusters are equal *)

  val compare : t * t -> order
    (* Compares the grapheme clusters lexically *)

  val all : (UTF8.wchar -> bool) -> t -> bool
    (* Returns true iff all characters satisfy the predicate *)

  val exists : (UTF8.wchar -> bool) -> t -> bool
    (* Returns true iff there exists a character that satisfies the predicate *)

  val app : (UTF8.wchar -> unit) -> t -> unit
    (* Applies the function *)

end
