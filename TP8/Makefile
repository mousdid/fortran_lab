F90=gfortran


all:exec
exec:constantes.o algebre_mod.o syslin.o
	$(F90)  -o  exec $^
    %.o : %.f90
	$(F90)  -c  $^
clean:
	rm -f *.o *.mod $(EXE)
