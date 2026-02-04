
all: build example

build: wavm.c
	clang -o wavm -O3 $<

example: WAVMASM.hs
	mkdir -p example
	cd example; runghc ../$^

clean:
	rm -f wavm 
