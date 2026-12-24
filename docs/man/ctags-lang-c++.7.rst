.. _ctags-lang-c++(7):

==============================================================
ctags-lang-c++
==============================================================

Random notes about tagging C++ source code with Universal Ctags

:Version: 6.2.0
:Manual group: Universal Ctags
:Manual section: 7

SYNOPSIS
--------
|	**ctags** ... --languages=+C++ ...
|	**ctags** ... --language-force=C++ ...
|	**ctags** ... --map-C++=+.c++  ...
|	**ctags** ... --map-C++=+.cc  ...
|	**ctags** ... --map-C++=+.cpp  ...
|	**ctags** ... --map-C++=+.h  ...
|   ...

DESCRIPTION
-----------
This man page gathers random notes about tagging C++ source code.

EXPANDING MACROS DEFINED IN THE INPUT FILE
------------------------------------------
The experimental ``--param-CPreProcessor._expand=1`` option expands
macros defined in the same input file. The parser uses macro
definition tags to obtain the macro definitions, so the following
kind and fields must remain enabled for expansion to work:

* ``--kinds-C++=+d`` (macro definitions)
* ``--fields=+{signature}`` (macro parameters)
* ``--fields-C++=+{macrodef}`` (macro replacement text)

Macro definition tags in non-header files are also marked as file
scope. Keep the ``fileScope`` extra enabled when processing such files.

For example:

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

Change since "0.0"
~~~~~~~~~~~~~~~~~~

* New field ``section``

* New field ``alias``

Change since "1.1"
~~~~~~~~~~~~~~~~~~

* New kinds ``module`` and ``partition``

* New roles ``imported`` and ``exported`` for ``header`` kind

SEE ALSO
--------
:ref:`ctags(1) <ctags(1)>`,
:ref:`ctags-lang-ldscript(7) <ctags-lang-ldscript(7)>`,
`The new C/C++ parser <https://docs.ctags.io/en/latest/parser-cxx.html>`_ (https://docs.ctags.io/en/latest/parser-cxx.html)
