/* { dg-do compile { target vc4-*-* } } */

/* Exercise both call expanders with an absolute SRAM address.  */
#define SRAM_ENTRY 0x60010000

extern void external_target (void);

void
call_sram (void)
{
  ((void (*) (void)) SRAM_ENTRY) ();
}

int
call_sram_value (void)
{
  return ((int (*) (void)) SRAM_ENTRY) ();
}

void
call_symbol (void)
{
  external_target ();
}

/* { dg-final { scan-assembler-times {\tbl[ \t]+(?:r[0-9]+|lr)[ \t]*\n} 2 } } */
/* { dg-final { scan-assembler-times {\tbl[ \t]+external_target[ \t]*\n} 1 } } */
