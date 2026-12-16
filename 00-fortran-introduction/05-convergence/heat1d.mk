FC      = gfortran
FFLAGS  = -O2 -Wall -fcheck=bounds   # drop -fcheck=bounds for timing runs

heat1d: heat1d_mod.o heat1d.o
	$(FC) $(FFLAGS) -o $@ $^

%.o: %.f90
	$(FC) $(FFLAGS) -c $<

heat1d.o: heat1d_mod.o        # the program needs the module's .mod file first

clean:
	rm -f *.o *.mod heat1d
