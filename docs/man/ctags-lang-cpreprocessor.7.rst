.. _ctags-lang-cpreprocessor(7):

==============================================================
ctags-lang-cpreprocessor
==============================================================

Random notes about tagging CPreProcessor directives with Universal Ctags

:Version: 6.2.0
:Manual group: Universal Ctags
:Manual section: 7

SYNOPSIS
--------
|	**ctags** ... --language-force=CPreProcessor ...

DESCRIPTION
-----------
This man page gathers random notes about the ``CPreProcessor`` parser.

Unlike ordinary language parsers, ``CPreProcessor`` has no file name
extensions or patterns mapped to it by default. Instead, it is invoked
internally by parsers for languages that use the C preprocessor (such as
C, C++, CUDA, Asm, and LdScript). Users typically interact with it by
passing ``CPreProcessor``-specific parameters, kinds, roles, or fields
alongside a host language.

EXPANDING MACROS DEFINED IN THE INPUT FILE
------------------------------------------
The experimental ``--param-CPreProcessor._expand=1`` option expands
macros defined in the same input file for C, C++, and CUDA. The parser
uses macro definition tags to obtain the macro definitions, so the
following kind and fields must remain enabled for expansion to work
(where ``<LANG>`` is ``C``, ``C++``, or ``CUDA``):

* ``--kinds-<LANG>=+d`` (macro definitions)
* ``--fields=+{signature}`` (macro parameters)
* ``--fields-<LANG>=+{macrodef}`` (macro replacement text)

Macro definition tags in non-header files are also marked as file
scope. Keep the ``fileScope`` extra enabled when processing such files.

For example, with C:

.. code-block:: console

   $ ctags --param-CPreProcessor._expand=1 \
       --kinds-C=+d --fields=+'{signature}' --fields-C=+'{macrodef}' \
       --extras=+'{fileScope}' -o - input.c

With C++:

.. code-block:: console

   $ ctags --param-CPreProcessor._expand=1 \
       --kinds-C++=+d --fields=+'{signature}' --fields-C++=+'{macrodef}' \
       --extras=+'{fileScope}' -o - input.cpp

Disabling these settings to hide macro tags or their fields can
therefore prevent tags from being extracted from macro invocations.
See the C/C++ parser documentation linked below for the limitations
of this experimental feature.

VERSIONS
--------

See the output of

| **ctags** --describe-language=CPreProcessor

SEE ALSO
--------
:ref:`ctags(1) <ctags(1)>`,
:ref:`ctags-lang-asm(7) <ctags-lang-asm(7)>`,
:ref:`ctags-lang-c(7) <ctags-lang-c(7)>`,
:ref:`ctags-lang-c++(7) <ctags-lang-c++(7)>`,
:ref:`ctags-lang-cuda(7) <ctags-lang-cuda(7)>`,
:ref:`ctags-lang-ldscript(7) <ctags-lang-ldscript(7)>`,
`The new C/C++ parser <https://docs.ctags.io/en/latest/parser-cxx.html>`_ (https://docs.ctags.io/en/latest/parser-cxx.html)
