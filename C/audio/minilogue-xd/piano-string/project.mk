# #############################################################################
# Project Customization
# #############################################################################

PROJECT = piano_string

UCSRC = piano_string.c

UCXXSRC =

UINCDIR =

# Let 'sqrtf' compile to the FPU's square root instruction alone. Otherwise,
# the compiler adds a fallback call to the C library to set 'errno', which
# needs system calls that a user oscillator does not have, and linking fails.
UDEFS = -fno-math-errno

ULIB = 

ULIBDIR =
