Regression tests of the command line tools. Neither GeneWeb nor LaTeX is
needed: for mkBook they are replaced by small scripts.

  $ mkdir -p gw2l_dist/tex tmp livres etc
  $ echo test > gw2l_dist/version.txt

Index: page ranges and folded lines must not be lost.

  $ printf '%s\n' '\begin{theindex}' '' \
  >   '  \item Dupont, Alain, 5, 9' '  \item Dupont, Bernard, 12--14' \
  >   '  \item Dupont, Claude, 12--14, 20' '  \item Dupont, Bernard, photo 1.1.1, 13' \
  >   '  \item Un titre vraiment tres long,' > tmp/f.ind
  $ printf '\t\t26\n\n\\end{theindex}\n' >> tmp/f.ind
  $ mkTweekInd -family f 2> /dev/null
  $ grep item tmp/f.ind
  \item Dupont, Alain : pages 5, 9
  \item Dupont, Bernard : pages 12--14, photo 1.1.1 page 13
  \item Dupont, Claude : pages 12--14, 20
  \item Un titre vraiment tres long : page 26

mkUpdImgl keeps empty lines, and does not need the data of mkNewGw.

  $ ocaml make_dict.ml
  $ ls *.dat
  dict1.dat
  list1.dat
  $ printf 'un\n\ndeux\n(IMGID 7 jean.0 dupont)\n' > tmp/f.tex
  $ mkUpdImgl -family f 2> /dev/null
  $ cat tmp/f.tmp
  un
  
  deux
  «\,R\&D, 50\% d'image\_1\,»
  \ref{img_ref_7.4.1.2}.2 page \pageref{img_ref_7.4.1.2};

But not before a line break: LaTeX has no line to end after an empty line.

  $ printf 'un\n\n \\\\\ndeux\n\n\ntrois\n' > tmp/f.tex
  $ mkUpdImgl -family f 2> /dev/null
  $ cat tmp/f.tmp
  un
   \\
  deux
  
  
  trois

mkUpdImgl fails, without leaving a truncated file, on an unknown image.

  $ rm tmp/f.tmp
  $ printf 'un\n(IMGID 99 jean.0 dupont)\nperdu\n' > tmp/f.tex
  $ mkUpdImgl -family f 2>&1 | tail -1
  Failure("image 99 is not in who_is_where.txt")
  $ mkUpdImgl -family f 2> /dev/null
  [1]
  $ ls tmp/f.tmp 2> /dev/null
  [2]

Credits are plain text, not LaTeX.

  $ printf '%%%%%%PHOTOCREDITS%%%%%%\n' > tmp/f.tex
  $ printf 'photo\tl\t1\t1.1.1\tf.jpg\tA & B, my_site\n' > tmp/f.pcredits
  $ mkPhotoCredits -family f 2> /dev/null
  $ cat tmp/f.tex
  \par\noindent \textbf{A \& B, my\_site}~: 1.1.1.
  

Tools report their failures.

  $ rm tmp/f.ind
  $ mkTweekInd -family f 2> /dev/null
  [1]

mkBook, with stubs which record how they are called.

  $ chmod +x stubs/*
  $ cp stubs/mkTex stubs/mkNewGw stubs/mkUpdImgl gw2l_dist/
  $ cp "$(command -v mkTweekInd)" "$(command -v mkPhotoCredits)" gw2l_dist/
  $ export PATH="$PWD/stubs:$PATH" GW_BIN="$PWD/stubs"
  $ book () { rm -rf tmp calls; mkBook -base b -family f -livres livres "$@" > log 2>&1; }

Without who_is_where.txt, the base itself is used and gwu/gwc are not run.
pdflatex runs until the page numbers are stable (here, four runs).

  $ book
  $ cat calls
  mkTex b
  mkUpdImgl b
  pdflatex 1
  makeindex
  pdflatex 2
  makeindex
  pdflatex 3
  makeindex
  pdflatex 4
  $ ls etc/b livres
  etc/b:
  tex
  
  livres:
  f.pdf

  $ book -once
  $ grep -c pdflatex calls
  1

With who_is_where.txt, b-new is built and used by all the following tools.

  $ mkdir livres/f-inputs; touch livres/f-inputs/who_is_where.txt
  $ book
  $ head -5 calls
  gwu
  mkNewGw b
  gwc
  mkTex b-new
  mkUpdImgl b-new

A page which could not be fetched: the book is made, but this is reported.

  $ MKTEX_EXIT=3 book
  [3]
  $ grep -c INCOMPLETE log
  1
  $ MKTEX_EXIT=2 book
  [1]

The password is not shown by the verbose mode.

  $ book -v -passwd hg:secret
  $ grep -c secret log
  0
  [1]
  $ grep -c 'passwd \*\*\*' log
  3
