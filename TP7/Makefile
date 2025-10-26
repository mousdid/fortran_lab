F90=gfortran

all:exec
exec:constantes_modes.o edo_mod.o shema_mod.o res_edo.o
	$(F90)  -o exec $^
    %.o : %.f90
	$(F90)  -c $^
clean:
	rm -f *.o *.mod $(EXE)
