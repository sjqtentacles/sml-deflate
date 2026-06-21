fun runAllSuites () =
  ( Harness.reset ()
  ; DeflateTests.run ()
  ; EncodeTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
