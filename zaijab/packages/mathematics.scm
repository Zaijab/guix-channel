(define-module (zaijab packages mathematics)
  #:use-module (guix packages)
  #:use-module (guix git-download)
  #:use-module (guix download)
  #:use-module (guix build-system cmake)
  #:use-module (guix build-system gnu)
  #:use-module (guix gexp)
  #:use-module (guix utils)
  #:use-module (gnu packages)
  #:use-module (gnu packages algebra)
  #:use-module (gnu packages autotools)
  #:use-module (gnu packages base)
  #:use-module (gnu packages bash)
  #:use-module (gnu packages bdw-gc)
  #:use-module (gnu packages bison)
  #:use-module (gnu packages boost)
  #:use-module (gnu packages check)
  #:use-module (gnu packages compiler-tools)
  #:use-module (gnu packages compression)
  #:use-module (gnu packages dbm)
  #:use-module (gnu packages gcc)
  #:use-module (gnu packages libffi)
  #:use-module (gnu packages maths)
  #:use-module (gnu packages multiprecision)
  #:use-module (gnu packages ncurses)
  #:use-module (gnu packages pkg-config)
  #:use-module (gnu packages python)
  #:use-module (gnu packages readline)
  #:use-module (gnu packages tbb)
  #:use-module (gnu packages time)
  #:use-module (gnu packages web)
  #:use-module (gnu packages xml)
  #:use-module ((guix licenses) #:prefix license:))

(define-public memtailor
  (package
    (name "memtailor")
    (version "1.5")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Macaulay2/memtailor")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "09hklhkbf11m2v4yyblsgybfi7ilc5ymbyv93p6hmk8y5ldnrwbr"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=ON")))
    (native-inputs (list googletest))
    (home-page "https://github.com/Macaulay2/memtailor")
    (synopsis "C++ library of special purpose memory allocators")
    (description
     "Memtailor is a C++ library of special purpose memory allocators.  It
offers an arena allocator, which allocates and frees memory in last-in
first-out order much like the stack but without its size limit, and a memory
pool for many allocations of a fixed size, such as the nodes of a linked list.
Both are faster and more predictable than the general-purpose allocator, and
the arena can free many allocations at once.  Memtailor is used by Mathic and
Mathicgb.")
    (license license:bsd-3)))

(define-public mathic
  (package
    (name "mathic")
    (version "1.7")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Macaulay2/mathic")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "11m8sklkpc80fss6550fx2sq02ykd7chjyw79rc0i84k9blisvdp"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=ON")))
    (native-inputs (list googletest))
    ;; Installed headers include memtailor headers.
    (propagated-inputs (list memtailor))
    (home-page "https://github.com/Macaulay2/mathic")
    (synopsis "C++ data structures for Gröbner basis computation")
    (description
     "Mathic is a C++ library of data structures designed for use in Gröbner
basis computation.  It includes data structures for ordering S-pairs,
performing divisor queries and ordering polynomial terms during polynomial
reduction.  The data structures are templates, so they work with the
monomial, term and coefficient representations of the program using them.
Mathic is used by Mathicgb and Macaulay2.")
    (license license:lgpl2.0+)))

(define-public mathicgb
  (package
    (name "mathicgb")
    (version "1.6")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Macaulay2/mathicgb")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0zb62qzbwci1f1ammchvvhhbj9w9jr14nbnvd5bf8ly3c40knxbm"))
       (modules '((guix build utils)))
       ;; Remove a PDF whose source is not distributed.
       (snippet
        #~(delete-file "doc/slides.pdf"))))
    (build-system cmake-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "-DBUILD_SHARED_LIBS=ON" "-Dwith_tbb=ON")))
    (native-inputs (list googletest))
    ;; Installed headers include mathic, memtailor and TBB headers, and
    ;; mathicgb.pc lists them in Requires.
    (propagated-inputs (list mathic memtailor tbb))
    (home-page "https://github.com/Macaulay2/mathicgb")
    (synopsis "Compute Gröbner bases and signature Gröbner bases")
    (description
     "Mathicgb is a library and a command-line program, @command{mgb}, for
computing Gröbner bases and signature Gröbner bases of ideals in polynomial
rings over prime fields.  It implements the Buchberger algorithm, a linear
algebra (F4-style) variant of it and signature-based algorithms, and can run
them on several threads.  It is built on the data structures of Mathic and is
used by Macaulay2.")
    (license license:gpl2+)))

(define-public frobby
  (package
    (name "frobby")
    (version "0.10.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Macaulay2/frobby")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0fmz5v8nwkhirrzzdizvzjhz1gh97fcixphcndsbsfa3mkf4c414"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "--disable-static")
      ;; Also run the split_* test groups, which are skipped by default.
      #:make-flags
      #~(list "TEST_LEVEL=full")))
    (native-inputs (list autoconf automake libtool))
    ;; frobby.h includes gmp.h.
    (propagated-inputs (list gmp))
    (home-page "https://github.com/Macaulay2/frobby")
    (synopsis "Computations with monomial ideals")
    (description
     "Frobby is a library and a command-line program for computations with
monomial ideals.  It computes Euler characteristics, Hilbert series, maximal
standard monomials, primary, irreducible and Alexander dual decompositions,
associated primes, and Frobenius numbers, and translates between the ideal
formats of Macaulay2, Singular, CoCoA4, Monos and 4ti2.")
    (license license:gpl2+)))

(define-public mpsolve
  (package
    (name "mpsolve")
    (version "3.2.3")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://numpi.dm.unipi.it/wp-content/uploads"
                           "/2025/08/mpsolve-" version ".tar.bz2"))
       (sha256
        (base32 "0w9r1dwkz2hyanl6di3i3nh3a0vc65v3x476lmikny4cd6f26bhz"))
       (modules '((guix build utils)))
       ;; Regenerate the scanner and parser with flex and bison.
       (snippet
        #~(for-each delete-file
                    '("src/libmps/monomial/tokenizer.c"
                      "src/libmps/monomial/yacc-parser.c")))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "--disable-static" "--disable-examples" "--disable-ui"
              "--disable-graphical-debugger" "--disable-documentation")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'unpack 'skip-failing-test
            (lambda _
              ;; test_secsolve_integer failed once in a two-round build, but
              ;; passed 80 standalone and parallel reruns; skip it so the
              ;; build does not fail at random.  The other secular equation
              ;; tests still run.
              (substitute* "src/tests/check_secsolve.c"
                (("^ *tcase_add_test \\(tc_secular, test_secsolve_integer\\);")
                 ""))
              (when (zero? (system* "grep" "-q"
                                    "tc_secular, test_secsolve_integer"
                                    "src/tests/check_secsolve.c"))
                (error "failed to skip test_secsolve_integer")))))))
    (native-inputs (list bison check flex pkg-config))
    ;; mps/mpc.h, included by mps/mps.h, includes gmp.h.
    (propagated-inputs (list gmp))
    (home-page
     "https://numpi.dm.unipi.it/scientific-computing-libraries/mpsolve/")
    (synopsis "Multiprecision polynomial solver")
    (description
     "MPSolve (Multiprecision Polynomial Solver) is a C library and a
command-line program for computing the roots of univariate polynomials and
secular equations to arbitrary precision.  It uses the Aberth iteration and
returns each root with a guaranteed inclusion radius, increasing the working
precision only where it is needed.  Polynomials can be given by their
coefficients, in the Chebyshev basis, or through user-defined evaluation
routines.")
    (license license:gpl3+)))

(define-public csdp
  (package
    (name "csdp")
    (version "6.2.0")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/coin-or/Csdp")
             (commit (string-append "releases/" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "08fs6vr9gcdybp3ixkbl9zvd9l92lgzf3alzvmzzlhhlv4wwc20f"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      ;; Replace the upstream flags, which use -march=native, -Ofast and
      ;; static linking.
      #~(list (string-append "CC="
                             #$(cc-for-target))
              (string-append "CFLAGS=-O2 -fPIC -fopenmp -ansi -Wall"
                             #$(if (target-64bit?) " -DBIT64" "")
                             " -DUSEOPENMP -DSETNUMTHREADS -DUSESIGTERM"
                             " -DUSEGETTIME -I../include")
              "LIBS=-L../lib -lsdp -llapack -lopenblas -lm")
      #:test-target "unitTest"
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          (add-after 'check 'check-results
            (lambda* (#:key tests? #:allow-other-keys)
              ;; The unitTest target only writes the solver output.
              (when tests?
                (invoke "grep" "-q" "Success: SDP solved" "test/theta1.out")
                (invoke "grep" "-q" "Success: SDP solved" "test/g50.out"))))
          (replace 'install
            (lambda _
              (for-each (lambda (program)
                          (install-file program
                                        (string-append #$output "/bin")))
                        '("solver/csdp" "theta/theta" "theta/graphtoprob"
                          "theta/complement" "theta/rand_graph"))
              (install-file "lib/libsdp.a"
                            (string-append #$output "/lib"))
              (copy-recursively "include"
                                (string-append #$output "/include/csdp")))))))
    (inputs (list lapack openblas))
    (home-page "https://github.com/coin-or/Csdp")
    (synopsis "Semidefinite programming solver")
    (description
     "CSDP (C Semidefinite Programming) is a C library and a command-line
program for solving semidefinite programming problems, which optimize a linear
function over positive semidefinite matrices subject to linear constraints.
It uses a predictor-corrector variant of the primal-dual interior point
method, reads problems in the SDPA sparse format and can use several threads.
It also includes a program for computing the Lovász theta number of a
graph.")
    (license license:cpl1.0)))

(define-public cohomcalg
  (package
    (name "cohomcalg")
    (version "0.32")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/BenjaminJurke/cohomCalg")
             (commit (string-append "v" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0ffz71w2808jddy075wpfd74si5h220q35kqd2ij0khjpxyqlhpn"))
       (modules '((guix build utils)))
       ;; Remove pre-built Windows binaries and PDF files.
       (snippet
        #~(begin
            (delete-file-recursively "old")
            (for-each delete-file
                      (find-files "." "\\.(exe|pdf)$"))))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "CC="
                             #$(cxx-for-target))
              (string-append "LD="
                             #$(cxx-for-target)))
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          ;; There is no test suite.  As a smoke test, run the bundled
          ;; example inputs; their expected output is not distributed.
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (for-each (lambda (input)
                            (invoke "bin/cohomcalg" input))
                          ;; P31SU8.in takes days to compute.
                          (delete "bin/P31SU8.in"
                                  (find-files "bin" "\\.in$"))))))
          (replace 'install
            (lambda _
              (install-file "bin/cohomcalg"
                            (string-append #$output "/bin")))))))
    (home-page "https://github.com/BenjaminJurke/cohomCalg")
    (synopsis "Compute sheaf cohomology of line bundles on toric varieties")
    (description
     "cohomCalg computes the dimensions of sheaf cohomology groups of
holomorphic line bundles on toric varieties, using the algorithm of
Blumenhagen, Jurke, Rahn and Roschy.  The toric variety is given by its
weight matrix and the Stanley-Reisner ideal, and the program reports the
contributing monomials along with the cohomology dimensions.  These
computations arise in string theory and in algebraic geometry.")
    ;; cohomCalg is GPLv3.  It bundles a modified copy of PolyLib, which
    ;; cannot be replaced by an unmodified PolyLib; most of its files are
    ;; GPLv3+, but alpha.c, ehrhart.c, errormsg.c, matrix.c, polyhedron.c,
    ;; polyparam.c, vector.c and polylib/types.h carry an older notice for
    ;; GPL version 2 only.
    (license (list license:gpl3 license:gpl3+ license:gpl2))))

(define-public topcom
  (package
    (name "topcom")
    (version "1.1.2")
    (source
     (origin
       (method url-fetch)
       (uri (string-append
             "https://www.wm.uni-bayreuth.de/de/team/rambau_joerg"
             "/TOPCOM-Downloads/TOPCOM-"
             (string-join (string-split version #\.) "_") ".tgz"))
       (sha256
        (base32 "1dla6za9l8s97cl1932dk3rbcpgfiln8zagy85j0axjvxra0gcag"))
       (modules '((guix build utils)))
       ;; Remove the bundled tarballs of GMP, cddlib and QSopt_ex and build
       ;; against the system GMP and cddlib instead.
       (snippet
        #~(begin
            (delete-file-recursively "external")
            ;; Make the bootstrap phase regenerate configure.
            (delete-file "configure")
            (substitute* "configure.ac"
              (("AC_SUBST\\(\\[AM_LDFLAGS\\].*")
               "")
              (("^ *make -C external.*")
               ""))
            (substitute* "Makefile.am"
              (("^EXTRA_DIST.*")
               ""))
            (substitute* '("lib-src/Makefile.am" "lib-src-reg/Makefile.am"
                           "src/Makefile.am" "src-reg/Makefile.am"
                           "wrap-gmp-gmpxx/Makefile.am")
              (("-I\\.\\./external/include")
               "")
              (("\\.\\./external/lib/libcddgmp\\.a")
               "-lcddgmp"))))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list (string-append "CPPFLAGS=-I"
                             #$(this-package-input "cddlib") "/include/cddlib"))
      #:phases
      #~(modify-phases %standard-phases
          ;; There is no test suite; check two computations against the
          ;; results shipped in examples/.
          (replace 'check
            (lambda* (#:key tests? #:allow-other-keys)
              (when tests?
                (with-output-to-file "cube_4.out"
                  (lambda ()
                    (invoke "src/cube" "4")))
                (invoke "diff" "examples/cube_4.dat" "cube_4.out")
                (with-input-from-file "examples/D2xD2.dat"
                  (lambda ()
                    (with-output-to-file "D2xD2.out"
                      (lambda ()
                        (invoke "src/points2nalltriangs" "--nosymmetries")))))
                ;; examples/DkxDl.results lists 108 triangulations.
                (let ((count (call-with-input-file "D2xD2.out"
                               read)))
                  (unless (eqv? count 108)
                    (error "wrong number of triangulations" count)))))))))
    (native-inputs (list autoconf automake))
    (inputs (list cddlib gmp))
    (home-page "https://www.wm.uni-bayreuth.de/de/team/rambau_joerg/TOPCOM/")
    (synopsis "Triangulations of point configurations and oriented matroids")
    (description
     "TOPCOM (Triangulations of Point Configurations and Oriented Matroids)
is a collection of programs for computing triangulations of point
configurations and oriented matroids.  It enumerates all triangulations or
those connected by flips, counts them, can take symmetries into account,
computes fine, regular and placing triangulations, and checks whether a
triangulation is regular.")
    (license license:gpl2+)))

(define-public gfan-0.8
  (package
    (name "gfan")
    (version "0.8beta")
    (source
     (origin
       (method url-fetch)
       (uri (string-append "https://users-math.au.dk/jensen/software"
                           "/gfan/gfan" version ".tar.gz"))
       (sha256
        (base32 "1vmvrrrylmqrkls3fq0dp7vxa3wz85fwyyzknj7hzi8pygjq8y7s"))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:make-flags
      #~(list (string-append "PREFIX="
                             #$output)
              (string-append "CC="
                             #$(cc-for-target))
              (string-append "CXX="
                             #$(cxx-for-target))
              ;; Do not build with -march=native.
              "VECTORISE="
              ;; The default adds -L/usr/local.
              "CDD_LINKOPTIONS=-lcddgmp")
      #:phases
      #~(modify-phases %standard-phases
          (delete 'configure)
          ;; cddlib installs its headers under cddlib/, not cdd/.
          (add-after 'unpack 'fix-cdd-reference
            (lambda _
              (substitute* '("src/lp_cdd.cpp" "src/gfanlib_zcone.cpp"
                             "src/app_librarytest.cpp")
                (("#include \"cdd/")
                 "#include \"cddlib/")))))))
    (inputs (list cddlib gmp tbb))
    (home-page "https://users-math.au.dk/jensen/software/gfan/gfan.html")
    (synopsis "Compute Gröbner fans and tropical varieties")
    (description
     "Gfan is a collection of programs for computing Gröbner fans and
tropical varieties of polynomial ideals.  The Gröbner fan of an ideal
collects all of its reduced Gröbner bases in a polyhedral fan; Gfan
enumerates them, computes Gröbner walks, and computes tropical bases,
tropical prevarieties and tropical varieties, as well as general operations
on polyhedral cones and fans.")
    ;; LICENSE: "GNU GENERAL PUBLIC LICENSE" version 2 or any later version.
    (license license:gpl2+)))

(define-public palp/dimensions
  (package/inherit palp
    (arguments
     (substitute-keyword-arguments (package-arguments palp)
       ((#:phases phases)
        #~(modify-phases #$phases
            (add-after 'install 'install-dimension-variants
              (lambda* (#:key make-flags #:allow-other-keys)
                ;; Like Debian and Homebrew, also install the programs built
                ;; for polytopes of dimension up to 4, 5, 6 and 11.
                (for-each
                 (lambda (dimension)
                   (let ((suffix (string-append "-" (number->string dimension)
                                                "d.x")))
                     (invoke "make" "cleanall")
                     (apply invoke "make"
                            (string-append "CFLAGS=-O3 -DPOLY_Dmax="
                                           (number->string dimension))
                            make-flags)
                     (for-each (lambda (program)
                                 (copy-file (string-append program ".x")
                                            (string-append #$output "/bin/"
                                                           program suffix)))
                               '("class" "cws" "nef" "poly"))))
                 '(4 5 6 11))))))))))

;; The Emacs mode, a git submodule of the Macaulay2 repository.
(define macaulay2-emacs-mode
  (origin
    (method git-fetch)
    (uri (git-reference
          (url "https://github.com/Macaulay2/M2-emacs")
          (commit "aeac7105993337648eae572d2f8fbec3d4aeeaca")))
    (file-name (git-file-name "M2-emacs" "1.26.11"))
    (sha256
     (base32 "0y0l4yiyjxxnvxqs22bwzi1dmfwrvhg79522hjk9gp69axq71w58"))))

(define-public macaulay2
  (package
    (name "macaulay2")
    (version "1.26.11")
    (source
     (origin
       (method git-fetch)
       (uri (git-reference
             (url "https://github.com/Macaulay2/M2")
             (commit (string-append "release-" version))))
       (file-name (git-file-name name version))
       (sha256
        (base32 "0z8flhcrrrf3f7qg58myrd8arywf6s9mrbrsbk89b0pkdwi5xj63"))
       ;; In Guix proper this would be (search-patches ...).
       (patches (list (search-path %load-path
                       "zaijab/packages/patches/macaulay2-run-shell.patch")))
       (modules '((guix build utils)))
       ;; Remove bundled, minified JavaScript, CSS and fonts, and two
       ;; unused PDF files.  The Visualize package needs the webpack bundles
       ;; in Visualize/js to display graphs in a web browser; they are built
       ;; from npm packages that are not in Guix, so that feature is
       ;; unavailable.
       (snippet
        #~(with-directory-excursion "M2/Macaulay2/packages"
            (for-each delete-file-recursively
                      '("Style/katex" "Style/lunr.min.js"
                        "Style/prism.js"
                        "Style/prism.js.LICENSE.txt"
                        "Visualize/fonts"
                        "Visualize/js"
                        "MergeTeX/ex.pdf"
                        "MergeTeX/ex-parsed.pdf"))))))
    (build-system gnu-build-system)
    (arguments
     (list
      #:configure-flags
      #~(list "--with-system-libs"
              "--with-fplll"
              ;; Fail instead of downloading or building bundled libraries.
              "--disable-download"
              "--disable-building"
              ;; Pre-built documentation embeds example output, which records
              ;; timings, memory addresses and the build machine's CPU and
              ;; kernel.  Without it, 'help' renders documentation and runs
              ;; examples on demand.
              "--disable-documentation"
              ;; There is no /etc/os-release in the build environment.
              "--with-issue=Guix"
              ;; The default test limits depend on the build machine's
              ;; number of cores.
              "ULIMIT_T=no"
              "ULIMIT_V=no"
              ;; Boost.Stacktrace runs addr2line for backtraces at run time.
              ;; binutils is not an input, because its ld would then shadow
              ;; the ld wrapper.
              (string-append "ADDR2LINE="
                             #$(file-append binutils "/bin/addr2line"))
              (string-append "--with-boost-libdir="
                             #$(this-package-input "boost") "/lib")
              (string-append "CPPFLAGS=-I"
                             #$(this-package-input "cddlib") "/include/cddlib"))
      #:make-flags
      #~(list (string-append "SHELL="
                             #$(file-append bash-minimal "/bin/sh"))
              ;; Do not let Macaulay2 set its own resource limits when it
              ;; runs package tests, for the same reason.
              "ArgumentMode=defaultMode - SetUlimit")
      #:phases
      #~(modify-phases %standard-phases
          (add-after 'set-paths 'hide-gfortran-c++-headers
            (lambda _
              ;; configure requires a Fortran compiler (AC_PROG_FC), but
              ;; gfortran's copy of the libstdc++ headers, placed before
              ;; glibc's on CPLUS_INCLUDE_PATH, breaks <cfenv>.
              (setenv "CPLUS_INCLUDE_PATH"
                      (string-join (delete #$(file-append (this-package-native-input
                                                           "gfortran")
                                                          "/include/c++")
                                           (string-split (getenv
                                                          "CPLUS_INCLUDE_PATH")
                                                         #\:)) ":"))))
          (add-after 'unpack 'chdir
            (lambda _
              (chdir "M2")))
          (add-after 'chdir 'unpack-emacs-mode
            (lambda _
              (copy-recursively #$macaulay2-emacs-mode
                                "Macaulay2/editors/emacs")
              ;; These are regenerated with the newly built M2.
              (with-directory-excursion "Macaulay2/editors/emacs"
                (for-each delete-file
                          '("M2-symbols.el" "M2-emacs-help.txt" "M2-emacs.m2")))))
          ;; substitute* does not fail when a pattern does not match, so
          ;; each substitution below is followed by a check.
          (add-after 'chdir 'patch-shell
            (lambda* (#:key inputs #:allow-other-keys)
              (let ((sh (search-input-file inputs "bin/sh")))
                ;; Used by openIn "!command" and friends.
                (substitute* "Macaulay2/d/stdio.d"
                  (("\"/bin/sh\",\"-c\"")
                   (string-append "\"" sh "\",\"-c\"")))
                (invoke "grep" "-q" sh "Macaulay2/d/stdio.d")
                ;; Used by 'run'; see macaulay2-run-shell.patch.
                (substitute* "Macaulay2/d/scclib.c"
                  (("#define M2_SHELL \"/bin/sh\"")
                   (string-append "#define M2_SHELL \"" sh "\"")))
                (invoke "grep" "-q" sh "Macaulay2/d/scclib.c"))))
          (add-after 'chdir 'skip-failing-tests
            (lambda _
              ;; This test of nonminimal resolutions fails intermittently;
              ;; Debian skips it too.
              (substitute* "Macaulay2/packages/Complexes/FreeResolutionTests.m2"
                (("^-- Test of nonminimal resolutions" all)
                 (string-append "-- no-check-flag (fails intermittently)\n"
                                all)))
              (invoke "grep" "-q" "no-check-flag (fails intermittently)"
                      "Macaulay2/packages/Complexes/FreeResolutionTests.m2")
              ;; Without pre-built documentation, loading the documentation
              ;; of every package exceeds the test's memory limit, so stop
              ;; the release checklist before that check, as Debian does.
              (substitute* "Macaulay2/tests/normal/release-checklist.m2"
                (("^importFrom\\(Core, \"fetchRawDocumentation\"\\)" all)
                 (string-append "end\n" all)))
              (invoke "grep" "-q" "^end$"
                      "Macaulay2/tests/normal/release-checklist.m2")))
          (add-after 'unpack-emacs-mode 'remove-build-machine-details
            (lambda _
              ;; version#"compile node name" and version#"operating system
              ;; release" would record the host name and kernel release.
              (substitute* "configure.ac"
                (("AC_SUBST\\(NODENAME,.*")
                 "AC_SUBST(NODENAME,\"guix\")\n")
                (("AC_SUBST\\(REL,.*")
                 "AC_SUBST(REL,\"unknown\")\n"))
              (invoke "grep" "-q" "AC_SUBST(NODENAME,\"guix\")" "configure.ac")
              (invoke "grep" "-q" "AC_SUBST(REL,\"unknown\")" "configure.ac")))
          (add-before 'build 'set-up-environment
            (lambda _
              ;; Some packages write to the home directory.
              (setenv "HOME"
                      (string-append (getcwd) "/home"))
              (mkdir-p (getenv "HOME"))
              ;; ForeignFunctions tests dlopen these by name.  At run time,
              ;; users must likewise set LD_LIBRARY_PATH for libraries they
              ;; open with openSharedLibrary.
              (setenv "LD_LIBRARY_PATH"
                      (string-append #$(this-package-input "mpfr") "/lib:"
                                     #$(this-package-input "mpfi") "/lib"))))
          (add-after 'install 'replace-wrapper-script
            (lambda _
              ;; bin/M2 is a script that prepends the empty
              ;; lib/Macaulay2/lib directory to LD_LIBRARY_PATH, leaving an
              ;; empty entry, which means the current directory, when
              ;; LD_LIBRARY_PATH is unset.  M2-binary finds its installation
              ;; prefix on its own.
              (with-directory-excursion (string-append #$output "/bin")
                (delete-file "M2")
                (symlink "M2-binary" "M2"))))
          ;; This runs after 'strip and 'validate-runpath, which would
          ;; otherwise process the linked binaries of other packages.
          (add-after 'validate-runpath 'install-programs
            (lambda _
              ;; Macaulay2 looks for external programs in its own
              ;; libexec/Macaulay2/bin directory before PATH.
              (let ((programs (string-append #$output "/libexec/Macaulay2/bin")))
                (mkdir-p programs)
                (for-each (lambda (directory)
                            (for-each (lambda (file)
                                        (let ((link (string-append programs
                                                                   "/"
                                                                   (basename
                                                                    file))))
                                          (unless (file-exists? link)
                                            (symlink file link))))
                                      (find-files (string-append directory
                                                                 "/bin"))))
                          (list #$@(map (lambda (program)
                                          (this-package-input program))
                                        '("4ti2" "cohomcalg"
                                          "csdp"
                                          "gfan"
                                          "lrslib"
                                          "msolve"
                                          "nauty"
                                          "normaliz"
                                          "palp"
                                          "topcom")))))))
          (add-after 'install-programs 'check-installed
            (lambda* (#:key tests? #:allow-other-keys)
              ;; An empty environment catches commands and libraries the
              ;; installed program would otherwise find through the build
              ;; environment.  findProgram runs gfan through the link in
              ;; libexec/Macaulay2/bin, using the patched 'run'.
              (when tests?
                (invoke "env"
                        "-i"
                        (string-append "HOME="
                                       (getenv "HOME"))
                        (string-append #$output "/bin/M2")
                        "-q"
                        "--stop"
                        "-e"
                        (string-append "R = QQ[x,y,z]; "
                         "assert(rank (res coker vars R)_3 == 1); "
                         "findProgram(\"gfan\", \"gfan _version\"); " "exit 0"))))))))
    (native-inputs (list autoconf
                         automake
                         bison
                         flex
                         gfortran
                         googletest
                         libtool
                         pkg-config
                         time
                         which))
    (inputs (list 4ti2
                  bash-minimal
                  boost
                  cddlib
                  cohomcalg
                  csdp
                  eigen
                  fflas-ffpack
                  flint
                  fplll
                  frobby
                  gdbm
                  gfan-0.8
                  givaro
                  glpk
                  gmp
                  jansson
                  libffi
                  libgc
                  libxml2
                  lrslib
                  mathicgb
                  mpfi
                  mpfr
                  mpsolve
                  msolve
                  nauty
                  ncurses
                  normaliz
                  ntl
                  openblas
                  palp/dimensions
                  python
                  readline
                  singular
                  tbb
                  topcom
                  xz
                  zlib))
    (home-page "https://macaulay2.com")
    (synopsis "Software system for algebraic geometry and commutative algebra")
    (description
     "Macaulay2 is a software system for research in algebraic geometry and
commutative algebra.  It computes Gröbner bases, free resolutions of modules
over polynomial rings, Ext, Tor, local cohomology, and much more, and comes
with a library of over 300 packages written in its own language.  This
package includes an Emacs mode for running Macaulay2 sessions.  It does not
include pre-built HTML or Info manuals; the @code{help} command renders the
documentation, and runs its examples, on demand.")
    ;; Macaulay2 is GPLv2+; the Emacs mode is GPLv3+.
    (license (list license:gpl2+ license:gpl3+))))
