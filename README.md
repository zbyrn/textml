# `TextML`

A collection of libraries that handle displayed texts in Standard ML.

## Components

* [`structure WcWidth`](src/unicode/wcwidth.sig) implements the POSIX
[`wcwidth()`](https://pubs.opengroup.org/onlinepubs/007904975/functions/wcwidth.html)
function for quick estimation of the display width of characters.
* [`structure Grapheme`](src/unicode/grapheme.sig) implements _extended_
grapheme clusters in [Unicode® Standard Annex #29](https://unicode.org/reports/tr29/)
and display width of each cluster specified in
[Unicode® Standard Annex #11](https://www.unicode.org/reports/tr11/).

