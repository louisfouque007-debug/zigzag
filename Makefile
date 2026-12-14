
all: zigzag.exe
	dune exec ./zigzag.exe tests/test.zig

tests: zigzag.exe
	for f in tests/*/*.zig; do dune exec ./zigzag.exe $$f; done

zigzag.exe:
	dune build zigzag.exe

explain:
	menhir --base /tmp/parser --dump --explain parser.mly
	cat /tmp/parser.conflicts

clean:
	dune clean

.PHONY: all clean explain miniturtle.exe



