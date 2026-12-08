CC     = gcc
RACKET = racket
RM     = rm

runtime.o: runtime.c runtime.h
	$(CC) -c -g -std=c99 runtime.c

runtime-riscv.o: runtime.c runtime.h
	clang --target=riscv64-linux-gnu -c -g -std=c99 runtime.c -o $@

# natively on an Apple-silicon Mac
ifeq ($(shell uname -s)-$(shell uname -m),Darwin-arm64)
runtime-arm.o: runtime.c runtime.h
	$(CC) -c -g -std=c99 runtime.c -o $@
else
runtime-arm.o: runtime.c runtime.h
	clang --target=aarch64-linux-gnu -c -g -std=c99 runtime.c -o $@
endif

test: runtime.o
	$(RACKET) run-tests.rkt

clean: test-clean
	$(RM) -f *.o *.out *.exe *.s *~

test-clean:
	$(RM) -f tests/*.o tests/*.out tests/*.exe tests/*.s tests/*~
