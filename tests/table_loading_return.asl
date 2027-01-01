// Check that a direct return from a loaded table does not interfere with the
// result being set by `LoadTable`.
//
// `Load` is not checked separately since it uses the same code paths.
DefinitionBlock ("", "SSDT", 2, "RSACPI", "TESTTABL", 0xF0F0F0F0) {
    Method (MAIN) {
        Local0 = LoadTable("EXTR", "RSACPI", "EXTRTABL", "", "", "")

        // Local0 should be 1, not the 4 returned by the table. (And a zero
        // return value indicates success)
        Return (Local0 != 1)
    }
}

DefinitionBlock ("", "EXTR", 2, "RSACPI", "EXTRTABL", 1) {
    Return (4)
}
