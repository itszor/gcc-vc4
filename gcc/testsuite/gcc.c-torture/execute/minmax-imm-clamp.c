/* A MIN/MAX against a wide immediate whose source and destination are
   allocated to different registers.  The VC4 48-bit min.l/max.l form has
   one register field, so its source must be tied to the destination.  */

int a[3];

__attribute__ ((noinline)) int
f (int d, int x)
{
  for (int i = 0; i < 3; i++)
    if (i != d && a[i] > x)
      x = a[i];
  if (x > 150000)
    x = 150000;
  if (x < -100000)
    x = -100000;
  return x;
}

int
main (void)
{
  a[0] = -75000;
  a[1] = 0;
  a[2] = -75000;
  if (f (0, -75000) != 0)
    __builtin_abort ();
  if (f (1, -75000) != -75000)
    __builtin_abort ();
  a[1] = 500000;
  if (f (0, 0) != 150000)
    __builtin_abort ();
  a[1] = -500000;
  if (f (1, -400000) != -100000)
    __builtin_abort ();
  return 0;
}
