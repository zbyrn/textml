(* grapheme.sig
 * Author: Byron Zhong
 *
 * A grapheme, the smallest unit in writing.
 *)

structure Grapheme :> GRAPHEME = struct
  type t = string

  exception Malformed of string
    (* A malformed grapheme *)

  datatype kind = Printable of int | Other | Null

  structure UD = UnicodeData
  type wchar = UTF8.wchar

  fun nthWC (s: t, i: int) : UTF8.wchar option =
    let val get = UTF8.getu Substring.getc
        fun go (ss, i) =
          case get ss
            of NONE => NONE
             | SOME (wc, ss) =>
                 if i <= 0 then SOME wc else go (ss, i - 1)
    in  go (Substring.full s, i)
    end

  val toRaw = UTF8.explode
  val zero  = UTF8.encode (UTF8.fromAscii (chr 0))
  fun core c = valOf (nthWC (c, 0))
  fun comb c = List.tl (UTF8.explode c)

  fun kindOfC (c: UTF8.wchar) =
    case WcWidth.width c
      of ~1 => Other
       | 0  => if c = 0w0 then Null else Printable 0
       | w  => Printable w

  fun kindOf (c: t) = kindOfC (core c)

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
                 | Other => (SOME (Other, char), chars)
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

  val fromWChars = fromWChars' false true

  fun fromUTF8Unchecked s =
    if String.size s > 0 then
      s
    else
      raise Malformed s

  fun fromUTF8 s =
    case fromWChars (UTF8.explode s)
      of (SOME char, []) => char
       | _ => raise Malformed s

  val toUTF8 = Fn.id

  val compareRaw = String.compare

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

end
