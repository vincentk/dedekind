.PHONY: doc jlt jlt-proofs jlt-check clean

# `-shell-escape` is required by the `minted` package, which shells out to
# Pygments for syntax highlighting and native UTF-8 rendering of code
# listings (per #557).  Pygments is installed by the project-level
# `make ci-install-paper-deps` target.
LUALATEX := lualatex -shell-escape

# The retired paper (retired/paper.tex), kept as an archive, unadvertised.
doc: #dot
	cd retired && $(LUALATEX) paper.tex && biber paper && $(LUALATEX) paper.tex

# The Jlt paper (docs/paper/jlt/jlt.tex, programming.cls): lualatex, biber,
# then lualatex twice, since cross-references and the table of contents
# settle only on the second pass after the bibliography.  Every pass halts
# on the first error so a broken build fails `make`.
JLT_LUALATEX := $(LUALATEX) -interaction=nonstopmode -halt-on-error

jlt:
	cd jlt && $(JLT_LUALATEX) jlt.tex && biber jlt && $(JLT_LUALATEX) jlt.tex && $(JLT_LUALATEX) jlt.tex

# The proofs behind the Jlt paper (jlt/proofs/jlt-proofs.tex): the kernel in
# full and the proofs of the theorems the paper states.  Its references into
# the paper resolve against jlt/jlt.aux, so the paper is built first.
jlt-proofs: jlt
	cd jlt/proofs && $(JLT_LUALATEX) jlt-proofs.tex && biber jlt-proofs && $(JLT_LUALATEX) jlt-proofs.tex && $(JLT_LUALATEX) jlt-proofs.tex

# Fast gate for the Jlt paper: one pass, no bibliography.
jlt-check:
	cd jlt && $(JLT_LUALATEX) jlt.tex

# Build products of both papers; the PDFs stay.
clean:
	cd retired && rm -f paper.aux paper.bbl paper.bcf paper.blg paper.log paper.out paper.run.xml paper.toc paper.synctex.gz missfont.log
	rm -f jlt/jlt.aux jlt/jlt.bbl jlt/jlt.bcf jlt/jlt.blg jlt/jlt.log jlt/jlt.out jlt/jlt.run.xml jlt/jlt.toc jlt/jlt.synctex.gz jlt/missfont.log
	cd jlt/proofs && rm -f jlt-proofs.aux jlt-proofs.bbl jlt-proofs.bcf jlt-proofs.blg jlt-proofs.log jlt-proofs.out jlt-proofs.run.xml jlt-proofs.toc jlt-proofs.synctex.gz
	rm -rf _minted jlt/_minted jlt/proofs/_minted
