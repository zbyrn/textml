structure Test :> sig
  val main : 'a -> OS.Process.status
end = struct
  val allTests = [
    (GraphemeBreakTest.name, GraphemeBreakTest.run),
    (EmojiTest.name, EmojiTest.run)
  ]

  fun red s =
    ANSITerm.toString [ANSITerm.FG ANSITerm.Red] ^ s ^ ANSITerm.toString []

  fun runOne ((name, run), hasFailed) =
    let val () = print ("Running " ^ name ^ " ...\n")
        val { pass, fail } = run ()
        val total = pass + fail
    in  if fail = 0 then
          ((case total
              of 0 => print "  no tests\n"
               | 1 => print "  pass the test.\n"
               | 2 => print "  pass both tests.\n"
               | _ => print ("  pass all " ^ Int.toString total ^ " tests.\n"));
           hasFailed)
        else
          (print (red ("  failed " ^ Int.toString fail ^ " out of " ^
                       Int.toString total ^ " tests\n"));
           true)
    end

  fun main _ : OS.Process.status =
    if foldl runOne false allTests then
      OS.Process.failure
    else
      OS.Process.success
end
