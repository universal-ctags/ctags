# "::=" is the immediate-expansion assignment of POSIX and GNU make 4.0.
objdir ::= build
srcs::=$(wildcard *.c)

# ":::=" is the immediate-with-escape assignment of POSIX and GNU make 4.4.
banner :::= $(objdir)/banner
escaped:::=100$$

# A target-specific variable.
debug: CFLAGS ::= -g
debug: prog

# Double-colon rules are still targets.
clean::
	rm -f $(objdir)/*.o

clean:: extra
	rm -f prog

after = 1
