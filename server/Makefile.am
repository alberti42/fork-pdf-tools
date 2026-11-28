bin_PROGRAMS = epdfinfo
epdfinfo_CFLAGS = -Wall $(glib_CFLAGS) $(gio_CFLAGS) $(poppler_glib_CFLAGS) \
			$(poppler_CFLAGS) $(png_CFLAGS)
# Need -lm to link libm.so.6
epdfinfo_LDADD =  $(glib_LIBS) $(gio_LIBS) $(poppler_glib_LIBS) $(poppler_LIBS) \
			$(png_LIBS) libsynctex.a $(zlib_LIBS) -lm
epdfinfo_SOURCES = epdfinfo.c epdfinfo.h

noinst_LIBRARIES = libsynctex.a
libsynctex_a_SOURCES = synctex_parser.c synctex_parser_utils.c synctex_parser.h	\
			synctex_parser_local.h synctex_parser_utils.h
libsynctex_a_CFLAGS = -w $(zlib_CFLAGS) -DSYNCTEX_USE_LOCAL_HEADER

if HAVE_W32
epdfinfo_LDADD += -lshlwapi
endif

SYNCTEX_UPSTREAM = svn://tug.org/texlive/trunk/Build/source/texk/web2c/synctexdir
SYNCTEX_FILES = synctex_parser.c		\
		synctex_parser.h		\
		synctex_parser_readme.txt	\
		synctex_parser_utils.c		\
		synctex_parser_utils.h		\
		synctex_parser_version.txt      \
		synctex_version.h		\
		synctex_parser_advanced.h


# Check that the program runs: see test/smoke-test.  CI builds it on
# the systems autobuild knows (.github/workflows/server-build.yml).
check-local: epdfinfo$(EXEEXT)
	$(srcdir)/test/smoke-test ./epdfinfo $(srcdir)/../test/test.pdf

synctex-pull:
	@if [ -n "$$(git status --porcelain)" ]; then \
		git status; \
		echo "Not checking-out files into a dirty work-directory"; \
		false; \
	fi
	for file in $(SYNCTEX_FILES); do \
		svn export --force $(SYNCTEX_UPSTREAM)/$$file; \
	done
