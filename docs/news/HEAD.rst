======================================================================
Changes in 6.?.?
======================================================================

This page lists only the most significant changes as remembered.  Use
git-log to review changes not enumerated here, especially in language
parsers.

Critical bug fixes
---------------------------------------------------------------------

* fixes a bug where a guest parser with a regex rule using postrun flag
  could enter an infinite loop.
* fixes bugs where a regex rule using the ``postrun`` flag did not match,
  used a wrong line number or pattern, saw a trailing newline, or hung in
  a guest parser.
* fixes a bug where ``--_interactive`` mode did not exit on fatal errors
  occurring before entering the interactive main loop (such as option
  parsing errors).
* fixes an out-of-bounds read when ``--_xformat`` contains an
  unterminated ``%{...}`` field name.
* fixes undefined behavior in the ``bitshift`` operator of optscript
  when the shift count is 32 or more, or -32 or less, or when the
  shifted integer is negative. Following PostScript, ``bitshift`` now
  always fills the vacated bits with zero, so a right shift of a
  negative integer no longer keeps the sign: ``-8 -1 bitshift`` gives
  2147483644 instead of -4.
* fixes multiple guest-area bugs in ``main/read.c`` and ``main/lregex.c``:
  wrong line numbers and patterns in multiline/multitable/PEG guest parsers,
  broken guest offsets on CR-LF files (fixing PHP ``wp-guest-crlf``) and
  non-zero start columns, duplicated ``File.lineFposMap`` entries in thin
  areas, and a heap-use-after-free when ``#line`` directives appear in a
  guest area.

Common enhancement
---------------------------------------------------------------------
* Makes ``--_interactive=sandbox`` option work with musl libc.
* Removes the temporary file used for writing tags to stdout (``-o -``
  and ``--_interactive``) right after creating it, so the file no
  longer stays behind when ctags is killed. This doesn't apply to
  Windows.
* Parsers that use ``--_mtable-regex-<LANG>`` option, for example
  Terraform, SCSS and PuppetManifest, are much faster for large input
  files.

New and extended options and their flags
---------------------------------------------------------------------

New option: ``--stack-limit=<bytes>``

    Limits stack usage in parsers that support the stack guard.
    The following parsers use it:

    * V
    * Go
    * PHP
    * Zephir
    * Java
    * C#
    * D

New option: ``--describe-language=<language>``

    Prints the various aspects of the parser implementing the language.
    The stack guard status is reported as ``unknown``, ``in-use``,
    ``recursive-unguarded``, or ``no-recursion``.

New column, VER in the output of ``--list-{kinds-full,roles,fields,extras,params,pseudo-tags}`` options

    Indicates the versions of ctags output (or the parser) introducing the
    item in the list.

Extend ``--map-<LANG>=`` and ``--langmap=`` options to choose a parser using regular expressions

	``--map-<LANG>=[+]%REXPR%`` (or ``--langmap=<LANG>:[+]%REXPR%``) maps relative-paths
	that match the regular expression to the given language.

	The new ``--list-map-rexprs`` lists all regular-expression-based mappings.

	``--list-maps`` has also been extended to include regular-expression-based mappings.

Readtags expression help

    ``readtags -H`` now describes the ``roles`` and ``inherits`` fields as
    strings (or ``#f`` when absent), rather than lists. The field values
    themselves have not changed.

Incompatible changes
---------------------------------------------------------------------
Messages for broken symlinks are now emitted at NOTICE level instead of
WARNING.  They are shown by default, but can be suppressed with the
``--quiet`` option.

Building with pegof now requires an explicit ``--with-pegof=PATH`` option.

Parser related changes
---------------------------------------------------------------------
TOML and Cargo:

    * Enable both parsers by default again. The TOML parser now stops on
      malformed UTF-8 and handles multiline strings, non-decimal integers,
      and keys containing supplementary Unicode characters.
    * Support TOML 1.1 escapes, times with optional seconds, and multiline
      inline tables with optional trailing commas.

GDScript:

    * Record a quoted script path and an optional inner class in inheritance
      tags, as in ``extends "base.gd".Nested``.

JavaScript:

    * A new field "properties" was added to indicate that a field or
      member of a class is static.
    * Class member names prefixed with # are recognized as private.
    * Fix two bugs where the parser lost track of the end of a function body.
      One was a statement like ``var a = 1, b;`` or ``a = 1, b();``.  The
      other was a value right before the closing brace, as in ``{ x = y }``
      or ``const { c = [] } = o;``.  Functions after them could be missing
      from the tags file or get the wrong scope.
    * Fix a bug where a trailing spread element in an object literal with
      the closing brace on the next line (e.g. ``{ ...options\n }``) caused
      the parser to end the enclosing function or class body early.
      Definitions after it could be missing from the tags file or get the
      wrong scope.
    * Fix a bug where ``<`` or ``/`` right after ``++`` or ``--``, as in
      ``if (i-- < n)`` or ``half = n++ / 2``, started a JSX element or a
      regular expression.  Definitions after it could be missing from the
      tags file.
    * Skip default values in destructuring patterns, as in
      ``var {c = {a: 1}} = o;`` or ``var [x = [a, 2], y] = o;``.  An object
      or array literal used as a default value was parsed as a part of the
      pattern, which made bogus variable tags such as ``1`` and ``a``.
      Definitions after such a pattern could also be missing from the tags
      file.
    * Parse a class expression passed as a call argument or placed in an
      array, as in ``customElements.define("x-a", class extends HTMLElement
      {})``, as a class.  It used to be read as an object literal, so its
      methods were missing from the tags file.
    * Accept reserved words such as ``default``, ``catch``, ``for`` or ``new``
      as property and method names.  The object or class used to be cut off at
      the first one, so it and everything after it went missing from the tags
      file.

TypeScript:

    * Tag consecutive class fields that have no type annotations,
      initializers, or trailing semicolons.

PHP:

    * Support union, intersection and DNF types, and the return types
      ``static`` and ``callable``.  The body of a function with such a return
      type was read as a part of the class, so its local variables were tagged
      as properties.  The types are recorded in the ``typeref`` and
      ``signature`` fields as they are written: ``int|string``, ``?Foo``,
      ``(Foo&Bar)|null``.
    * Fill the ``typeref`` field of properties that have a default value, and
      fix it for qualified and ``readonly`` ones.  ``readonly Foo\Bar $x`` had
      ``typeref:unknown:readonlyFooBar``.
    * Fix a bug where a qualified name was cut at a reserved word, as in
      ``namespace App\Output\Default;`` or ``use App\Interface\Color;``.
      Such aliases were missing from the tags file, and names in such a
      namespace got the wrong scope.
    * Fix a bug where ``namespace`` in an expression, as in
      ``new Pool(namespace: $name)`` or ``namespace\check()``, was read as a
      declaration.  The definitions after it got the wrong scope.
    * Fix a bug where an attribute, as in ``#[Route('/x')]`` or
      ``function f(#[Target('x')] ?Foo $f = null)``, was read as a
      comment.  The rest of the line was dropped, so definitions after an
      attribute that is followed by code, or that spans several lines,
      could be missing from the tags file.  A new parser-specific parameter
      ``--param-PHP.parseAttributes=true|false`` (default: ``true``) is
      also added to allow treating ``#[...]`` as a ``#`` line comment for
      older PHP code.
    * Tag every name in a constant list, as in ``const A = 1, B = 2;``, and
      typed class constants of PHP 8.3, as in ``const string NAME = 'x';``.
      Only the first name of a list used to be tagged, and a typed constant
      was not tagged at all.

C#:

    * Fix a bug that prevents the parser from extracting methods
	  if the method has nullable parameters.

Meson:

    * Extract config vars defined inside configuration_data({...}).

Python:

    * Support type statements.
    * Support type parameters in class and function definitions
      (``class C[T](Base)`` and ``def f[T](x: T) -> T``).  The
      ``inherits``, ``signature``, and ``typeref`` fields, and the tags
      for the parameters were missing.
    * Treat Cython-specific keywords (``cdef``, ``cimport``, ``cpdef``,
      ``extern``, and ``inline``) as soft keywords so that ordinary Python
      symbols with those names are extracted as tags.
    * Read f-strings and t-strings whose replacement fields span lines,
      hold comments, or reuse the outer quotes.  Definitions after such a
      string could be missing from the tags file.
    * Attach ``end`` fields to the classes and functions left open at the end
      of an input file whose last line has no newline.

Clojure:

    * Verify namespace when extracting tag.

      The older version doesn't consider NAMESPACE when processing
      input like (NAMESPACE/defn foo ...).

      With this change, the parser emits ``functions`` and/or
      ``namespaces`` kind tags only if NAMESPACES is
      "``clojure.core``".  For the other namespaces, the parser emits
      "``unknown``" kind tags.

SQL:

    * Fill the ``end`` field for table, view, function, and procedure tags.
    * Tag all names in comma-separated variable declarations inside
      ``BEGIN ... END`` blocks, not just the first.
      This syntax is part of SQL/PSM.
    * Fill typeref field of variables declared in the SQL/PSM, PL/{SQL,pgSQL}
      syntaxes.
    * Add ``type`` kind to extract ``t`` in "``CREATE TYPE t ...``".
    * Tag the schema name in SQLite ``ATTACH [DATABASE] ... AS schema`` statements.

QemuHX:

    * Extract command in ``{ "command", ...``.
    * Implement a selector arbitrating Haxe and QemuHX parsers, both handling
	  ``.hx`` file extension.

Go:

    * Add ``receiver`` field to ``func`` kind tags.
    * Fix a bug in ``type ( ... )`` declarations: the types after an alias were
      tagged as aliases, without their members and methods.
    * Fix a bug where the parser lost track of the end of a value in a
      parenthesized ``var`` or ``const`` declaration when one bracketed part
      directly followed another, as in ``f(x)(y)``, ``m["k"](x)``,
      ``f[T]()``, or ``func() { ... }``.  Names after it could be missing from
      the tags file, and names in the function body could be tagged.
    * Fix a bug where methods after a struct type term in an interface, as in
      ``~struct { Code string }``, were missing from the tags file.
    * Fix a bug where names on the line after a trailing ``|`` in a
      parenthesized ``var`` or ``const`` declaration were tagged as if they
      were declared there.
    * Include type terms in the ``inherits`` field of ``interface`` kind tags.
      The terms of a union are separated by ``|``: an interface with
      ``~float32 | ~float64`` has ``inherits:~float32|~float64``.
    * Start supporting generics:
      + Add ``tparam`` kind to extract type parameters, and
      + Add ``tparams`` field to ``func``, ``struct``, ``interface``, ``type``,
        and ``talias`` kind tags.

Rust:

    * Add ``macro`` field.
      The Rust parser now extracts definition-like constructs found
      in macro arguments as tags. For such tags, the parser records
      the name of the enclosing macro invocation in the ``macro`` field.

DosBatch:

    * Add ``batchfile`` kind to extract the names of batch files passed to ``call`` command.
      New ``called`` role is used for recording batch files.
    * Add ``called`` role to ``label`` kind for recording labels passed to ``call`` command.

CMake:

    * Add ``module`` kind for extracting ``MODULE`` in ``Include(MODULE)``.

Java:

    * Add ``record`` kind for extracting ``RECORD`` in ``record RECORD(...)``.

HTML:

    * Extract ``h4``, ``h5``, and ``h6`` contents.

Fortran:

    * Fill ``end`` field.

C and C++:

    * In C, recognize function prototypes following an inline struct,
      union, or enum definition, such as ``struct S { int x; } make_s(void);``.
    * Parse the C23 ``typeof_unqual`` specifier and ``_BitInt`` type, and
      expressions in decltype-like parameters such as ``decltype(a + b)``.

Verilog and SystemVerilog:

    * The opt-in ``backtickMacro`` extra adds a backtick-prefixed tag for
      each macro definition. Bare macro tags are unchanged.

Perl:

    * Preserve non-ASCII bytes in identifiers.
      Non-ASCII characters in subroutine names, package names, etc., are
      now preserved instead of being cut at the first non-ASCII byte.

Ruby:

    * Tag singleton methods defined with a literal name using
      ``define_singleton_method`` or ``self.define_singleton_method``.
    * Skip the bodies of here documents (#454).
      Text like ``def`` or ``class`` in a here document was tagged, and
      ``end`` or ``if`` in it broke the scopes of the tags after it.
    * Add ``heredoc``/``h`` kind (disabled by default) with ``endmarker``
      role and ``end`` field for extracting here-document markers.

CPreProcessor/C/C++/CUDA:

    * Extract files embedded with #embed with newly introduced ``datafile``/``b``
      kind.
    * Handle the C23 and C++23 ``#elifdef`` and ``#elifndef`` directives as
      ``#elif``.  Definitions in such a branch after ``#if 0`` were missing
      from the tags file.

Make:

    * Tag variables assigned with ``::=`` and ``:::=`` as macros
      instead of targets (#4662).

New parsers
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
The following parsers have been added:

* SINEX: to handle SINEX (Solution INdependent EXchange) files
* Netfilter: to handle the output of "nft list ..." command
* Prolog
* DBusService
* GoMod
* Odin

Changes about parser specific kinds, roles, fields, and extras
~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

.. See the output of ./misc/news.bash man [v6.2.0]

Readtags
---------------------------------------------------------------------

* Update the bundled libreadtags to version 0.5.0.

* Update the bundled libreadtags to commit ``d99e9057`` (post-0.6.0).
  This brings the following behavior changes to ``readtags``:

  * Fix binary search failures on long tag lines (> 512 bytes), long
    final lines, and duplicate tags at offset 0 (libreadtags#59), and
    bound empty-line scanning to O(E).
  * Align binary search ordering with canonical escaping and raw-byte
    sorting specified in :ref:`tags(5) <tags(5)>` (libreadtags#30,
    libreadtags#70).  Non-canonically escaped entries (such as lowercase
    ``\x1b`` or ``\x09``) in sorted tags files may not match under
    binary search; pass ``-s0`` to force linear search.
  * Make case-insensitive matching (``-i``) use locale-independent ASCII
    case folding so non-ASCII bytes are not folded incorrectly under
    non-C locales (e.g., ``en_US.iso885915``).
  * **(Incompatible change)** The ``NAME`` action (``tagsFind()``) now
    searches only regular tags and no longer matches pseudo-tags
    (``!_...``).  Use ``-D`` or ``-P`` to access pseudo-tags.

* Add ``list`` operator to the filter and sorter engines.
  The operator was available only in the formatter expression.

  You can use ``member`` and ``list`` together.

  e.g. With the following command line, you can list only tag entries
  having ``z`` or ``p`` as their kind.

  .. code-block:: console

	 $ readtags -et tags -Q '(member $kind (list "z" "p" ))' -l

Merged pull requests
---------------------------------------------------------------------

.. note::

   This list is imperfect. masatake cleaned up some pull requests before
   merging. Though his name is used in "... by ...", he is not the primary
   contributor of the pull requests. See git log for more defatils.

.. generated by ./misc/news.bash pr [v6.2.0...]

Issues close or partially closed via above pull requests
---------------------------------------------------------------------

.. generated by ./misc/news.bash issue [v6.1.0...]
