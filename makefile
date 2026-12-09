FC:=gfortran
DAY:=02
FOLDER:= day-$(DAY)
SRCS = $(wildcard $(FOLDER)/*.f90)
PROGRAM = output

.PHONY: all clean

all: $(PROGRAM) run

$(PROGRAM): $(SRCS)
	$(FC) -o $(FOLDER)/$@ $^

run: 
	(cd $(FOLDER) && ./$(PROGRAM))

clean:
	rm -rf  */output