## PAYBOOK - GnuCOBOL build
##
## Programs are compiled as separately-callable modules. PAYCALC is the
## entry point for the batch run; the rest are CALL'd from it.

COBC      := cobc
COBFLAGS  := -Wall -fformat=fixed -I copy
SRCDIR    := src
BLDDIR    := build

PROGRAMS  := PAYCALC TAXCALC OVRTIM PAYUTIL PAYRPT
MODULES   := $(addprefix $(BLDDIR)/,$(addsuffix .so,$(PROGRAMS)))

.PHONY: all clean test

all: $(BLDDIR) $(BLDDIR)/PAYCALC $(MODULES)

$(BLDDIR):
	mkdir -p $(BLDDIR)

$(BLDDIR)/%.so: $(SRCDIR)/%.cbl | $(BLDDIR)
	$(COBC) -m $(COBFLAGS) -o $@ $<

$(BLDDIR)/PAYCALC: $(SRCDIR)/PAYCALC.cbl | $(BLDDIR)
	$(COBC) -x $(COBFLAGS) -o $@ $<

test: all
	cd data && DB_HOME=. ../$(BLDDIR)/PAYCALC

clean:
	rm -rf $(BLDDIR)
