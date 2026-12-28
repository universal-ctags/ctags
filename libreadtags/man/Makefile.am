EXTRA_DIST = libreadtags.3.rst.in tags.5.rst.in

if HAVE_RST2MAN
man_MANS = libreadtags.3 tags.5
CLEANFILES = $(man_MANS) libreadtags.3.rst

libreadtags.3.rst: $(srcdir)/libreadtags.3.rst.in
	$(AM_V_GEN)$(SED) -e 's|[@]VERSION[@]|$(PACKAGE_VERSION)|g' $< > $@

libreadtags.3: libreadtags.3.rst
	$(AM_V_GEN)$(RST2MAN) $< $@

tags.5: $(srcdir)/tags.5.rst.in
	$(AM_V_GEN)$(RST2MAN) $< $@
endif
