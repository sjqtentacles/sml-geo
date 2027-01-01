fun runAllSuites () =
  ( Harness.reset ()
  ; GeoTests.run ()
  ; GeoTests2.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
