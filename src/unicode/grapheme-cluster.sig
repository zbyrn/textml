signature GRAPHEME_CLUSTER = sig
  val cluster: UTF8.wchar list -> Grapheme.t list
  val cluster': string -> Grapheme.t list
end
