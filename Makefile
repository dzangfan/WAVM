
all: build example

build: wavm.c
	clang -o wavm -O3 $<

example: WAVMASM.hs
	runghc $^

clean:
	rm -f wavm example-*.wavm
