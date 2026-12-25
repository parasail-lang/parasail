# Makefile used at AdaCore to build the strict Ada lexer/parser
# You must run this Makefile from parser/build

PROCS=0
RM=rm -rf
GNATCHOP=gnatchop
GNATMAKE=gnatmake

.PHONY: all clean ada-parser

all: build

build: ada-parser

ada-parser: ../gen/ada_strict_tokens.ads

../gen/ada_strict_tokens.ads: ../ada_strict_lex.l ../ada_strict.y
	@rm -f bin
	@ln -s ../../parser/build/bin bin
	@mkdir -p ../gen
	$(RM) ada_strict.y ada_strict_lex.l ada_strict.verbose
	cp ../ada_strict.y ../ada_strict_lex.l .
	bin/ayacc ada_strict.y verbose "=>" on debug "=>" off
	bin/aflex -i -s ada_strict_lex.l
	cd ../gen; $(GNATCHOP) -w ../build/ada_strict*.ad?
	$(RM) ada_strict*.ad? ada_strict.y ada_strict_lex.l

clean:
	$(RM) ../gen/* ada_strict*.ad? *.verbose bin
