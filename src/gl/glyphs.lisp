(defpackage #:lisp-graphics/gl/glyphs
  (:use #:cl)
  (:documentation "The built-in alphabet, as bitmaps, and nothing that knows
what a texture is.

DRAWN AND NOT COMPUTED, which is horror-lge's finding and the reason this file
is a table rather than four rules and a loop. Its first EXIT sign derived each
letter from strokes -- a spine and three bars for the E, two diagonals for the X
-- and at seven pixels tall none of them survived the arithmetic: what came out
was obviously meant to be lettering and was readable as nothing. Its digits went
the same way and were redrawn by hand for the same reason. A letterform at this
size is not the limit of a curve, it is a decision about which five texels are
lit, and there is no arithmetic that makes that decision well.

ONE ONE IS WORTH LOOKING AT. Written as a bare right-hand column the numeral is
one texel out of five, and over a door at corridor distance that is not a
numeral, it is a scratch: horror-lge read 101 as two marks and a block while 102
read perfectly, which is what pointed at the glyph rather than at the mapping.
The 1 here has a flag and a foot, and so does the lowercase l, for the same
reason -- and the l has a foot the i has not, so the two are not one glyph.

THE CELL IS FIVE WIDE AND EIGHT TALL AND EVERY GLYPH FILLS ALL EIGHT ROWS. Rows
zero to six stand on the baseline and row seven is the descender, which is what
g j p q y and the comma reach into. A five by seven font with the descenders
clipped is a font in which page and pace are the same word.

THE TABLE IS IN CODE ORDER FROM SPACE, AND THE LABEL IS NOT THE KEY. Entry N is
the character whose code is +FIRST-CODE+ plus N; the one-character string in
front of each row exists so that a person editing this file can see what they
are drawing, and lisp-graphics/test/font checks the two against each other. The last
entry is +TOFU+, the box that stands in for a character no font has: it is a
glyph like any other so that a missing character costs a lookup and never a
branch at the draw.")
  (:export #:+cell-width+ #:+cell-height+ #:+advance+ #:+line-height+
           #:+bearing-x+ #:+bearing-y+ #:+first-code+ #:+last-code+ #:+tofu+
           #:+ink+ #:+glyphs+ #:rows-of #:label-of #:codes))
(in-package #:lisp-graphics/gl/glyphs)

(defparameter +cell-width+ 5)
(defparameter +cell-height+ 8)

(defparameter +advance+ 6
  "How far the pen moves for one glyph: the cell and one column of paper. A
monospaced advance and not a fitted one, because kerning five texels is a lie --
the space between two letters would have to be a fraction of a texel to be worth
measuring, and a fraction of a texel is exactly the thing that turns a row of
digits into a row of scratches.")

(defparameter +line-height+ 10
  "The distance from one line's top to the next: one row of leading, eight rows
of cell, one row of leading. Two lines of text touch at a line height of eight
and a descender collides with the next line's ascender, so the two texels are
not slack.")

(defparameter +bearing-x+ 0)
(defparameter +bearing-y+ 1
  "How far down the line box the cell starts, which is the leading row above it.
Measured DOWN from the top of the line and never up from a baseline: this engine
puts text on a screen where y grows downward and on a quad where it does too, so
a baseline convention would change sign between the two and one of them would be
upside down.")

(defparameter +ink+ #\#
  "The character that means a lit texel. Anything else is paper.")

(defparameter +first-code+ 32)
(defparameter +last-code+ 126)
(defparameter +tofu+ 127
  "The code of the fallback box. One past printable ASCII, so no string anybody
types can name it and every string that needs it gets it.")

(defparameter +glyphs+
  #((" " "     " "     " "     " "     " "     " "     " "     " "     ")
    ("!" "  #  " "  #  " "  #  " "  #  " "  #  " "     " "  #  " "     ")
    ("\"" " # # " " # # " "     " "     " "     " "     " "     " "     ")
    ("#" " # # " " # # " "#####" " # # " "#####" " # # " " # # " "     ")
    ("$" "  #  " " ####" "# #  " " ### " "  # #" "#### " "  #  " "     ")
    ("%" "##   " "##  #" "   # " "  #  " " #   " "#  ##" "   ##" "     ")
    ("&" " ##  " "#  # " "#  # " " ##  " "#  # " "#   #" " ### " "     ")
    ("'" "  #  " "  #  " "     " "     " "     " "     " "     " "     ")
    ("(" "   # " "  #  " " #   " " #   " " #   " "  #  " "   # " "     ")
    (")" " #   " "  #  " "   # " "   # " "   # " "  #  " " #   " "     ")
    ("*" "     " " # # " "  #  " "#####" "  #  " " # # " "     " "     ")
    ("+" "     " "  #  " "  #  " "#####" "  #  " "  #  " "     " "     ")
    ("," "     " "     " "     " "     " "     " "     " "  #  " " #   ")
    ("-" "     " "     " "     " "#####" "     " "     " "     " "     ")
    ("." "     " "     " "     " "     " "     " "     " "  #  " "     ")
    ("/" "    #" "    #" "   # " "  #  " " #   " "#    " "#    " "     ")
    ("0" " ### " "#   #" "#  ##" "# # #" "##  #" "#   #" " ### " "     ")
    ("1" "  #  " " ##  " "  #  " "  #  " "  #  " "  #  " " ### " "     ")
    ("2" " ### " "#   #" "    #" "   # " "  #  " " #   " "#####" "     ")
    ("3" "#####" "   # " "  ## " "    #" "    #" "#   #" " ### " "     ")
    ("4" "   # " "  ## " " # # " "#  # " "#####" "   # " "   # " "     ")
    ("5" "#####" "#    " "#### " "    #" "    #" "#   #" " ### " "     ")
    ("6" "  ## " " #   " "#    " "#### " "#   #" "#   #" " ### " "     ")
    ("7" "#####" "    #" "   # " "  #  " " #   " " #   " " #   " "     ")
    ("8" " ### " "#   #" "#   #" " ### " "#   #" "#   #" " ### " "     ")
    ("9" " ### " "#   #" "#   #" " ####" "    #" "   # " " ##  " "     ")
    (":" "     " "     " "  #  " "     " "     " "  #  " "     " "     ")
    (";" "     " "     " "  #  " "     " "     " "     " "  #  " " #   ")
    ("<" "   # " "  #  " " #   " "#    " " #   " "  #  " "   # " "     ")
    ("=" "     " "     " "#####" "     " "#####" "     " "     " "     ")
    (">" " #   " "  #  " "   # " "    #" "   # " "  #  " " #   " "     ")
    ("?" " ### " "#   #" "    #" "   # " "  #  " "     " "  #  " "     ")
    ("@" " ### " "#   #" "# ###" "# # #" "# ###" "#    " " ### " "     ")
    ("A" " ### " "#   #" "#   #" "#####" "#   #" "#   #" "#   #" "     ")
    ("B" "#### " "#   #" "#   #" "#### " "#   #" "#   #" "#### " "     ")
    ("C" " ### " "#   #" "#    " "#    " "#    " "#   #" " ### " "     ")
    ("D" "#### " "#   #" "#   #" "#   #" "#   #" "#   #" "#### " "     ")
    ("E" "#####" "#    " "#    " "#### " "#    " "#    " "#####" "     ")
    ("F" "#####" "#    " "#    " "#### " "#    " "#    " "#    " "     ")
    ("G" " ### " "#   #" "#    " "#  ##" "#   #" "#   #" " ####" "     ")
    ("H" "#   #" "#   #" "#   #" "#####" "#   #" "#   #" "#   #" "     ")
    ("I" " ### " "  #  " "  #  " "  #  " "  #  " "  #  " " ### " "     ")
    ("J" "   ##" "    #" "    #" "    #" "    #" "#   #" " ### " "     ")
    ("K" "#   #" "#  # " "# #  " "##   " "# #  " "#  # " "#   #" "     ")
    ("L" "#    " "#    " "#    " "#    " "#    " "#    " "#####" "     ")
    ("M" "#   #" "## ##" "# # #" "#   #" "#   #" "#   #" "#   #" "     ")
    ("N" "#   #" "##  #" "# # #" "#  ##" "#   #" "#   #" "#   #" "     ")
    ("O" " ### " "#   #" "#   #" "#   #" "#   #" "#   #" " ### " "     ")
    ("P" "#### " "#   #" "#   #" "#### " "#    " "#    " "#    " "     ")
    ("Q" " ### " "#   #" "#   #" "#   #" "# # #" "#  # " " ## #" "     ")
    ("R" "#### " "#   #" "#   #" "#### " "# #  " "#  # " "#   #" "     ")
    ("S" " ####" "#    " "#    " " ### " "    #" "    #" "#### " "     ")
    ("T" "#####" "  #  " "  #  " "  #  " "  #  " "  #  " "  #  " "     ")
    ("U" "#   #" "#   #" "#   #" "#   #" "#   #" "#   #" " ### " "     ")
    ("V" "#   #" "#   #" "#   #" "#   #" "#   #" " # # " "  #  " "     ")
    ("W" "#   #" "#   #" "#   #" "# # #" "# # #" "## ##" "#   #" "     ")
    ("X" "#   #" "#   #" " # # " "  #  " " # # " "#   #" "#   #" "     ")
    ("Y" "#   #" "#   #" " # # " "  #  " "  #  " "  #  " "  #  " "     ")
    ("Z" "#####" "    #" "   # " "  #  " " #   " "#    " "#####" "     ")
    ("[" " ### " " #   " " #   " " #   " " #   " " #   " " ### " "     ")
    ("\\" "#    " "#    " " #   " "  #  " "   # " "    #" "    #" "     ")
    ("]" " ### " "   # " "   # " "   # " "   # " "   # " " ### " "     ")
    ("^" "  #  " " # # " "#   #" "     " "     " "     " "     " "     ")
    ("_" "     " "     " "     " "     " "     " "     " "     " "#####")
    ("`" " #   " "  #  " "     " "     " "     " "     " "     " "     ")
    ("a" "     " "     " " ### " "    #" " ####" "#   #" " ####" "     ")
    ("b" "#    " "#    " "#### " "#   #" "#   #" "#   #" "#### " "     ")
    ("c" "     " "     " " ### " "#    " "#    " "#    " " ### " "     ")
    ("d" "    #" "    #" " ####" "#   #" "#   #" "#   #" " ####" "     ")
    ("e" "     " "     " " ### " "#   #" "#####" "#    " " ### " "     ")
    ("f" "  ## " " #   " "#### " " #   " " #   " " #   " " #   " "     ")
    ("g" "     " "     " " ####" "#   #" "#   #" " ####" "    #" " ### ")
    ("h" "#    " "#    " "#### " "#   #" "#   #" "#   #" "#   #" "     ")
    ("i" "  #  " "     " " ##  " "  #  " "  #  " "  #  " " ### " "     ")
    ("j" "   # " "     " "  ## " "   # " "   # " "   # " "#  # " " ##  ")
    ("k" "#    " "#    " "#  # " "# #  " "##   " "# #  " "#  # " "     ")
    ("l" " ##  " "  #  " "  #  " "  #  " "  #  " "  #  " " ### " "     ")
    ("m" "     " "     " "## # " "# # #" "# # #" "# # #" "# # #" "     ")
    ("n" "     " "     " "#### " "#   #" "#   #" "#   #" "#   #" "     ")
    ("o" "     " "     " " ### " "#   #" "#   #" "#   #" " ### " "     ")
    ("p" "     " "     " "#### " "#   #" "#   #" "#### " "#    " "#    ")
    ("q" "     " "     " " ####" "#   #" "#   #" " ####" "    #" "    #")
    ("r" "     " "     " "# ## " "##   " "#    " "#    " "#    " "     ")
    ("s" "     " "     " " ####" "#    " " ### " "    #" "#### " "     ")
    ("t" " #   " " #   " "#### " " #   " " #   " " #  #" "  ## " "     ")
    ("u" "     " "     " "#   #" "#   #" "#   #" "#   #" " ####" "     ")
    ("v" "     " "     " "#   #" "#   #" "#   #" " # # " "  #  " "     ")
    ("w" "     " "     " "#   #" "#   #" "# # #" "# # #" " # # " "     ")
    ("x" "     " "     " "#   #" " # # " "  #  " " # # " "#   #" "     ")
    ("y" "     " "     " "#   #" "#   #" "#   #" " ####" "    #" " ### ")
    ("z" "     " "     " "#####" "   # " "  #  " " #   " "#####" "     ")
    ("{" "   ##" "  #  " "  #  " " #   " "  #  " "  #  " "   ##" "     ")
    ("|" "  #  " "  #  " "  #  " "  #  " "  #  " "  #  " "  #  " "     ")
    ("}" "##   " "  #  " "  #  " "   # " "  #  " "  #  " "##   " "     ")
    ("~" "     " "     " " #  #" "# # #" "#  # " "     " "     " "     ")
    ("tofu" "#####" "#   #" "#   #" "#   #" "#   #" "#   #" "#####" "     "))
  "Every glyph, in code order from +FIRST-CODE+, as a label and eight rows.")

(defun %index (code)
  (if (<= +first-code+ code +last-code+)
      (- code +first-code+)
      (- +tofu+ +first-code+)))

(defun rows-of (code)
  "The eight rows of the glyph for CODE, top first, or the box for a code this
alphabet does not hold."
  (rest (aref +glyphs+ (%index code))))

(defun label-of (code)
  (first (aref +glyphs+ (%index code))))

(defun codes ()
  "Every code this alphabet holds, printable ASCII and then the box."
  (append (loop :for c :from +first-code+ :to +last-code+ :collect c)
          (list +tofu+)))
