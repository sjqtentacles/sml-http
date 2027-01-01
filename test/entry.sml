fun runAllSuites () =
  ( Harness.reset ()
  ; HttpTests.run ()
  ; HttpTests2.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
