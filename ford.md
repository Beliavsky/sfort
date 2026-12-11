---
project: sfort
summary: A Fortran interpreter: it compiles Fortran to bytecode and runs it on a virtual machine.
src_dir: ./src
         ./app
output_dir: ./build/ford
extensions: f90
fpp_extensions: F90
preprocess: false
predocmark: >
docmark: !
display: public
         protected
         private
source: true
graph: false
search: false
---

Documentation of sfort's source, made by [FORD](https://github.com/Fortran-FOSS-Programmers/ford)
from its comments: `ford ford.md` writes it to `build/ford`.

Comments marked `!>` describe the entity that follows them, and `!!` the
declaration they end. `python tools/ford_comments.py` marks the plain `!`
comments that sfort's code puts in those places.
