(* grapheme.sig
 * Author: Byron Zhong
 *
 * A grapheme, a.k.a a user-perceived character.
 *)

signature GRAPHEME = sig

  type t
    (* The type for a grapheme.
     *
     * Most of the time, a grapheme is the same as a printable char. But Unicode
     * allows modifiers to be attached to a "core" character to produce a new
     * glyph. E.g., Variation Selectors in CJK languages, and diacritics in IPA
     *
     * A value of type t can be thought of as:
     *   type t = { core : wchar, combiningCharacters: wchar list }.
     *)

  exception Malformed of string
    (* A malformed grapheme *)

  datatype kind
    = Printable of int (* a printable character of a given width *)
    | Other            (* an unprintable character *)
    | Null             (* U+0000 *)

  val toRaw : t -> UTF8.wchar list
    (* The raw representation of a grapheme *)

  val core  : t -> UTF8.wchar
    (* The core part of a grapheme *)

  val comb : t -> UTF8.wchar list
    (* The combining characters of a grapheme *)

  val fromUTF8  : string -> t
    (* [fromUTF8 str] returns a grapheme from a UTF8-encoded [str].
     *
     * This function checks whether [str] represents a single wchar or a legal
     * grapheme. It raises [Malformed str] of the string and the byte
     * position of failure if the validation fails. *)

  val fromUTF8Unchecked : string -> t
    (* [fromUTF8Unchecked str] returns a grapheme without any validation *)

  val toUTF8 : t -> string
    (* Encode a grapheme to a UTF8-encoded string *)

  val zero : t
    (* U+0000 *)

  val kindOf : t -> kind
    (* The kind of a grapheme *)

  val kindOfC : UTF8.wchar -> kind
    (* The kind of a unicode character *)

  val isPrintable : UTF8.wchar -> bool
    (* Return true iff a character is a printable character *)

  val isPrintableCore : UTF8.wchar -> bool
    (* Return true iff a character is printable and its width is not zero *)

  val isCombiningChar : UTF8.wchar -> bool
    (* Return true iff a character is a combining character *)

  val length : t -> int
    (* Returns the number of characters *)

  val width : t -> int
    (* Returns the width *)

  val nth : t * int -> UTF8.wchar
    (* [nth c i] returns the i-th character of c. Throws Subscript if out of
     * range. *)

  val get : t * int -> UTF8.wchar option
    (* [nth c i] returns the i-th character of c if within range. *)

  val append : t * UTF8.wchar -> t
    (* [append c m] appends the combining character [m] to [c]. If [m] is not a
     * combining character, it throws [Malformed (c ^ m)]. *)

  val combine : t * UTF8.wchar -> t option
    (* [combine c m] tries to append [m] to [c] and returns SOME of combined
     * char if [m] is a combining mark. *)

  val tryAppend : t * UTF8.wchar -> t
    (* [tryAppend c m] appends [m] to [c]. If [m] is not a combining character,
     * [c] is returned. *)

  val compareRaw : t * t -> order
    (* Compares the raw representations of characters *)

  val compareCore : t * t -> order
    (* Compares the core compoenents *)

  val all : (UTF8.wchar -> bool) -> t -> bool
    (* Returns true iff all characters satisfy the predicate *)

  val exists : (UTF8.wchar -> bool) -> t -> bool
    (* Returns true iff there exists a character that satisfies the predicate *)

  val app : (UTF8.wchar -> unit) -> t -> unit
    (* Applies the function *)

  val fromCharUnchecked : char -> t
    (* Returns a grapheme where the core is [char] *)

  val fromWCharUnchecked : UTF8.wchar -> t
    (* Returns a grapheme where the core is [wchar] *)
end
