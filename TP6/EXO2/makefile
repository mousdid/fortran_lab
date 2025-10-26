all : prog
prog:constantes.o quadrature.o  etude_err_quad.o
	gfortran -o prog constantes.o quadrature.o etude_err_quad.o
constantes.o:constantes.f90
	gfortran -c constantes.f90
quadrature.o: constantes.o quadrature.f90
	gfortran -c quadrature.f90
etude_err_quad.o: constantes.o quadrature.o etude_err_quad.f90
	gfortran -c etude_err_quad.f90
clean:
	rm -f *.o *.mod prog
