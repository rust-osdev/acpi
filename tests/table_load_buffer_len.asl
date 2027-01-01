// Adapated from the uACPI test "table-loading-0.asl", except with the `Load`
// claiming to be for a table that's larger than the provided buffer (which
// should fail)

DefinitionBlock ("", "DSDT", 2, "uTEST", "TESTTABL", 0xF0F0F0F0)
{
    Method (MAIN, 0, Serialized)
    {
        Name (WRLD, "World")

        /*
         * Method (PRT0, 0, NotSerialized)
         * {
         *     Return(Concatenate("Hello ", \MAIN.WRLD))
         * }
         */
        External(\PRT0, MethodObj)
        Name (TABL, Buffer {
            0x53,0x53,0x44,0x54,0x41,0x00,0x00,0x00,  /* 00000000    "SSDT@..." */
            0x02,0x86,0x75,0x54,0x45,0x53,0x54,0x00,  /* 00000008    "..uTEST." */
            0x54,0x45,0x53,0x54,0x54,0x41,0x42,0x4C,  /* 00000010    "TESTTAB0" */
            0xF0,0xF0,0xF0,0xF0,0x49,0x4E,0x54,0x4C,  /* 00000018    "....INTL" */
            0x31,0x03,0x22,0x20,0x14,0x1B,0x50,0x52,  /* 00000020    "1." ..PR" */
            0x54,0x30,0x00,0xA4,0x73,0x0D,0x48,0x65,  /* 00000028    "T0..s.He" */
            0x6C,0x6C,0x6F,0x20,0x00,0x5C,0x2E,0x4D,  /* 00000030    "llo .\.M" */
            0x41,0x49,0x4E,0x57,0x52,0x4C,0x44,0x00   /* 00000038    "AINWRLD." */
        })

        If (Load(TABL)) {
            Return ("Table 0 load succeeded but shouldn't")
        }

        Return (0)
    }
}
