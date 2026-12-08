# Makefile for CFAST, Version 7

# To use this makefile, select the appropriate compiler and OS from the list below. For example, to
# compile the 64 bit version of CFAST under Linux using the Intel compilers type:
#
# make intel_linux

# A make utility for windows may be downloaded from http://gnuwin32.sourceforge.net/packages/make.htm

# The variable VPATH defines where the source code is relative to the current directory

VPATH = ../../../Source/CFAST

ifeq ($(shell echo "check_quotes"),"check_quotes")
# windows
  GIT_HASH := $(shell ..\..\scripts\githash)
  GIT_DATE := $(shell ..\..\scripts\gitlog)
  BUILD_DATE := $(shell date /t) $(shell time /t)
  GIT_BRANCH := $(shell ..\..\scripts\gitbranch)
else
# linux/osx
  GIT_HASH := $(shell git describe --long --dirty)
  GIT_DATE := $(shell git log -1 --format=%cd)
  BUILD_DATE := $(shell date "+%b %d, %Y  %T")
  GIT_BRANCH := $(shell git rev-parse --abbrev-ref HEAD)
endif

GITINFO_BASE=-DGITHASH_PP=\"$(GIT_HASH)-$(GIT_BRANCH)\" -DGITDATE_PP=\""$(GIT_DATE)\""
GITINFO=-fpp $(GITINFO_BASE) -DBUILDDATE_PP=\""$(BUILD_DATE)\""
GITINFOGNU=-cpp $(GITINFO_BASE) -DBUILDDATE_PP=\""$(BUILD_DATE)\""

# Fortran 2023 requires GNU Fortran 14 or newer.
GNU_SOURCE_FLAGS = -std=f2023 -ffree-line-length-132 -Werror=line-truncation
INTEL_SOURCE_FLAGS = -stand f2023
INTEL_WIN_SOURCE_FLAGS = /stand:f23

# Definition of the object variables

objf = prec.o cfast_parameters.o cfast_structures.o cfast_data.o convection.o  \
       srev.o cfastexit.o utilities.o ssHeaders.o outputdebug.o compartments.o conduction.o flowfan.o flowhorizontal.o flowvertical.o fire.o \
       numerics.o radiation.o target.o outputsmv.o outputspreadsheet.o output.o solve.o initialization.o input_namelist.o input.o \
       cfast.o 

objwin = $(objf:.o=.obj)


# General Purpose Rules

no_target:
	@echo \******** You did not specify a make target \********
	@echo Please read the comments at the top of the makefile

.SUFFIXES: .f90 .f .o .obj

.f.o:
	$(FCOMPL) -c $(FFLAGS) $<
.f.obj:
	$(FCOMPL) -c $(FFLAGS) $<
.f90.o:
	$(FCOMPL) -c $(FFLAGS) $<
.f90.obj:
	$(FCOMPL) -c $(FFLAGS) $<

# ------------- Windows -------------------

gnu_win : FFLAGS = -O0 $(GNU_SOURCE_FLAGS) -finit-local-zero -ffpe-trap=invalid,zero,overflow -fbacktrace $(GITINFOGNU)
gnu_win : FCOMPL = gfortran
gnu_win : obj = cfast8_win
gnu_win : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

gnu_win_db : FFLAGS = -O0 -Og $(GNU_SOURCE_FLAGS) -finit-local-zero -ffpe-trap=invalid,zero,overflow -fbacktrace $(GITINFOGNU)
gnu_win_db : FCOMPL = gfortran
gnu_win_db : obj = cfast8_win_db
gnu_win_db : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

intel_win : FFLAGS = /O2 $(INTEL_WIN_SOURCE_FLAGS) /fp:consistent /fpconstant /traceback $(GITINFO)
intel_win : FCOMPL = ifx
intel_win : obj = cfast8_win
intel_win : $(objwin)
	$(FCOMPL) -o $(obj) $(FFLAGS) /F1000000000 $(objwin) 

intel_win_db : FFLAGS = /Qtrapuv /Qinit:snan /debug:full /Z7 /Od /warn:all /warn:nointerfaces /Qdiag-error:remark,warn,error /Qtrapuv /fp:consistent /fpconstant /traceback /check:all $(INTEL_WIN_SOURCE_FLAGS) $(GITINFO)
intel_win_db : FCOMPL = ifx
intel_win_db : obj = cfast8_win_db
intel_win_db : $(objwin)
	$(FCOMPL) -o $(obj) $(FFLAGS) /F1000000000 $(objwin)  	

# ------------- Linux -------------------
 
gnu_linux : FFLAGS = -O0 $(GNU_SOURCE_FLAGS) $(GITINFOGNU)
gnu_linux : FCOMPL = gfortran
gnu_linux : obj = cfast8_linux
gnu_linux : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

gnu_linux_db : FFLAGS = -O0 $(GNU_SOURCE_FLAGS) -ggdb -finit-real=snan -finit-integer=-999999 -Wall -Werror -Wunused-parameter -Wno-target-lifetime -fcheck=all -fbacktrace -ffpe-trap=invalid,zero,overflow -frecursive -ffpe-summary=none -fall-intrinsics -fbounds-check $(GITINFOGNU)
gnu_linux_db : FCOMPL = gfortran
gnu_linux_db : obj = cfast8_linux_db
gnu_linux_db : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

intel_linux : FFLAGS = -O2 $(INTEL_SOURCE_FLAGS) -traceback $(GITINFO)
intel_linux : FCOMPL = ifx
intel_linux : obj = cfast8_linux
intel_linux : $(objf)
	$(FCOMPL) -o $(obj) $(objf)

intel_linux_db : FFLAGS = -check all -warn all -diag-error=remark,warn,error -O0 -init=snan -traceback -g -fpe0 -fp-model strict $(INTEL_SOURCE_FLAGS) $(GITINFO)
intel_linux_db : FCOMPL = ifx
intel_linux_db : obj = cfast8_linux_db
intel_linux_db : $(objf)
	$(FCOMPL) -o $(obj) $(objf)

# ------------- macOS -------------------

gnu_macos : FFLAGS = -O0 $(GNU_SOURCE_FLAGS) -finit-local-zero -ffpe-trap=invalid,zero,overflow -ffpe-summary=none -fbacktrace $(GITINFOGNU)
gnu_macos: FCOMPL = gfortran
gnu_macos : obj = cfast8_macos
gnu_macos : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

gnu_macos_db : FFLAGS = -O0 $(GNU_SOURCE_FLAGS) -ggdb -finit-real=snan -finit-integer=-999999 -Wall -Werror -Wunused-parameter -Wno-target-lifetime -fcheck=all -fbacktrace -ffpe-trap=invalid,zero,overflow -frecursive -ffpe-summary=none -fall-intrinsics -fbounds-check $(GITINFOGNU)
gnu_macos_db : FCOMPL = gfortran
gnu_macos_db : obj = cfast8_macos_db
gnu_macos_db : $(objf)
	$(FCOMPL) $(FFLAGS) -o $(obj) $(objf)

intel_macos : FFLAGS = -O2 $(INTEL_SOURCE_FLAGS) -traceback $(GITINFO)
intel_macos : FCOMPL = ifx
intel_macos : obj = cfast8_macos
intel_macos : $(objf)
	$(FCOMPL) $(FFLAGS) -mmacosx-version-min=10.7 -o $(obj) $(objf)

intel_macos_db : FFLAGS = -fpp -check all -warn all -diag-error=remark,warn,error -O0 -g -traceback -fpe:0 -fp-model strict -fp-stack-check -FR $(INTEL_SOURCE_FLAGS) $(GITINFO)
intel_macos_db : FCOMPL = ifx
intel_macos_db : obj = cfast8_macos_db
intel_macos_db : $(objf)
	$(FCOMPL) $(FFLAGS) -mmacosx-version-min=10.7 -o $(obj) $(objf)

# *** Object Dependencies ***

# List the source basenames providing modules USEd by each file, including USE
# statements inside procedures. Omit intrinsic modules and modules in the same
# source file. Update these lists when adding or changing USE statements.
# Depend on objects rather than .mod timestamps: compilers may leave an unchanged
# .mod file untouched. These prerequisites also order clean parallel builds.

deps_cfast_parameters = prec
deps_cfast_structures = cfast_parameters prec
deps_cfast_data = cfast_parameters cfast_structures prec
deps_convection = cfast_data cfast_parameters cfast_structures prec
deps_cfastexit = cfast_data prec
deps_utilities = cfast_data cfast_parameters cfast_structures cfastexit prec
deps_ssHeaders = cfast_data cfast_parameters cfast_structures prec utilities
deps_outputdebug = cfast_data cfast_parameters cfast_structures prec ssHeaders utilities
deps_compartments = cfast_data cfast_parameters cfast_structures prec utilities
deps_conduction = cfast_data cfast_parameters cfast_structures convection prec
deps_flowfan = cfast_data cfast_parameters cfast_structures prec utilities
deps_flowhorizontal = cfast_data cfast_parameters cfast_structures outputdebug prec utilities
deps_flowvertical = cfast_data cfast_parameters cfast_structures prec utilities
deps_fire = cfast_data cfast_parameters cfast_structures cfastexit prec utilities
deps_numerics = cfast_data utilities
deps_radiation = cfast_data cfast_parameters cfast_structures fire numerics prec
deps_target = cfast_data cfast_parameters cfast_structures conduction convection fire numerics prec radiation
deps_outputsmv = cfast_data cfast_parameters cfast_structures cfastexit fire prec ssHeaders utilities
deps_outputspreadsheet = cfast_data cfast_parameters cfast_structures fire prec ssHeaders target utilities
deps_output = cfast_data cfast_parameters cfast_structures cfastexit fire prec target utilities
deps_solve = cfast_data cfast_parameters cfast_structures cfastexit compartments conduction convection \
             fire flowfan flowhorizontal flowvertical numerics output outputdebug outputsmv \
             outputspreadsheet prec radiation target utilities
deps_initialization = cfast_data cfast_parameters cfast_structures cfastexit numerics prec solve
deps_input_namelist = cfast_data cfast_parameters cfast_structures cfastexit fire prec
deps_input = cfast_data cfast_parameters cfast_structures cfastexit fire initialization input_namelist \
             numerics output prec utilities
deps_cfast = cfast_data cfastexit initialization input output prec solve utilities

# GNU compilers use .o on all platforms; Intel uses .obj on Windows.
# Generate both sets from the same lists (compatible with GNU Make 3.81).
$(foreach ext,o obj,$(foreach src,$(basename $(objf)),$(eval $(src).$(ext): $(addsuffix .$(ext),$(deps_$(src))))))

#-------------- refresh revision and build date on every build -----------

srev.o:	.FORCE
srev.obj:	.FORCE

.PHONY: .FORCE
.FORCE:

#*** Clean Target to remove Object and Module files ***

.PHONY : clean
clean:
	-rm -f *.o *.mod *.obj 

.PHONY : winclean
winclean:
	-erase *.o *.mod *.obj
