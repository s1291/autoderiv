FC     = gfortran
FFLAGS = -std=f2018 -Wall -Wextra -Wconversion -pedantic -fcheck=all -Jinclude
EXE    = main.exe
OBJS   = autoderiv.o main.o

$(EXE): $(OBJS)
	$(FC) $(FFLAGS) $(OBJS) -o $@

%.o: %.f90
	$(FC) $(FFLAGS) -c $< -o $@

# main.f90 uses the autoderiv module, so autoderiv.f90 must be compiled first.
main.o: autoderiv.o

.PHONY: clean
clean:
	$(RM) $(EXE) $(OBJS) include/*.mod
