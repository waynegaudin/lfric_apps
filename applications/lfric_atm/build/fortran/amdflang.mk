##############################################################################
# Local addition (not upstream): project specials for AMD amdflang (LLVM Flang).
# Mirrors gfortran.mk's UM physics precision promotion; no runtime checks.
##############################################################################
$(info Project specials for AMD Flang compiler)

export FFLAGS_UM_PHYSICS = -fdefault-real-8 -fdefault-double-8

FFLAGS_FASTD_INIT         = $(FFLAGS_INIT)
FFLAGS_FASTD_RUNTIME      = $(FFLAGS_RUNTIME)
