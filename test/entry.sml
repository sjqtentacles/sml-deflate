fun runAllSuites () =
  ( Harness.reset ()
  ; DeflateTests.run ()
  ; EncodeTests.run ()
  ; VectorTests.run ()
  ; FeatureTests.run ()
  ; ReviewTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
