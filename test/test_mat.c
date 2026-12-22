/*
 * Copyright (c) 2015-2026, The matio contributors
 * Copyright (c) 2005-2014, Christopher C. Hulbert
 * All rights reserved.
 *
 * SPDX-License-Identifier: BSD-2-Clause
 */

#include "matio_private.h"
#include <getopt.h>
#include <stdlib.h>
#include <stdarg.h>
#include <stdio.h>
#include <string.h>
#include <math.h>
#include <errno.h>
#if !defined(HAVE_STRCASECMP)
#define strcasecmp(a, b) strcmp(a, b)
#endif
#if defined(_MSC_VER) || defined(__MINGW32__) || (defined(__BORLANDC__) && !defined(__clang__))
#define SIZE_T_FMTSTR "Iu"
#else
#define SIZE_T_FMTSTR "zu"
#endif

static const char *optstring = "a:c:o:v:HLT:Vz";
static struct option options[] = {
    {"append", required_argument, NULL, 'a'},      {"class", required_argument, NULL, 'c'},
    {"output", required_argument, NULL, 'o'},      {"compress", no_argument, NULL, 'z'},
    {"mat-version", required_argument, NULL, 'v'}, {"help", no_argument, NULL, 'H'},
    {"help-test", required_argument, NULL, 'T'},   {"list-tests", no_argument, NULL, 'L'},
    {"version", no_argument, NULL, 'V'},           {NULL, 0, NULL, 0}};

static enum mat_ft mat_file_ver = MAT_FT_DEFAULT;
static enum matio_compression compression = MAT_COMPRESSION_NONE;

static const char *helpstr[] = {
    "",
    "Usage: test_mat [OPTIONS] test [TEST_OPTS]",
    "",
    "Runs various tests on the MAT file I/O library libmatio",
    "",
    "OPTIONS",
    "-a,--append d        Append variable in dimension d",
    "-c,--class c         Set variable class to 'c'",
    "-H,--help            This output",
    "-L,--list-tests      List of tests",
    "-o,--output filename Set the name of the output MAT file",
    "-T,--help-test TEST  help information on test TEST",
    "-v,--mat-version x   Set MAT file version to x (4, 5, 7.3)",
    "-V,--version         version information",
    "-z,--compress        Enable compression for MAT 5 files",
    "",
    "test        - name of the test to run",
    "TEST_OPTS   - If required, specify arguments to a test(See --help TEST)",
    "",
    "The classes recognized by the -c option are:",
    "  * double - Double precision floating point",
    "  * single - Single precision floating point",
    "  * int64  - 64-bit signed integer",
    "  * uint64 - 64-bit unsigned integer",
    "  * int32  - 32-bit signed integer",
    "  * uint32 - 32-bit unsigned integer",
    "  * int16  - 16-bit signed integer",
    "  * uint16 - 16-bit unsigned integer",
    "  * int8   - 8-bit signed integer",
    "  * uint8  - 8-bit unsigned integer",
    "",
    NULL};

static const char *helptestsstr[] = {
    "write_1d_numeric         - Write a real 1D numeric array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_2d_numeric         - Write a real 2D numeric array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_complex_1d_numeric - Write a complex 1D numeric array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_complex_2d_numeric - Write a complex 2D numeric array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_1d_logical         - Write a 1D logical array to a matlab file.",
    "write_2d_logical         - Write a 2D logical array to a matlab file.",
    "write_sparse             - Write a real 2D sparse array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_complex_sparse     - Write a complex 2D sparse array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_allzero_sparse     - Write a real 2D all-zero sparse array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "write_empty_2d_numeric   - Write an empty 2D numeric array to a matlab file.",
    "                           The class of the numeric array is set by the -c",
    "                           option or double if not set.",
    "",
    "    Structure Variable Tests",
    "================================================================",
    "write_struct_2d_numeric         - Write a structure with real 2D numeric",
    "                                  array to a matlab file. The class of the",
    "                                  numeric array is set by the -c option or",
    "                                  double if not set.",
    "write_struct_complex_2d_numeric - Write a structure with complex 2D numeric",
    "                                  array to a matlab file. The class of the",
    "                                  numeric array is set by the -c option or",
    "                                  double if not set.",
    "write_struct_2d_logical         - Write a structure with 2D logical arrays",
    "                                  to a matlab file.",
    "write_struct_char               - Write a structure with character arrays",
    "                                  to a matlab file.",
    "write_empty_struct              - Write empty structure and structure with",
    "                                  empty fields",
    "write_after_failure             - Write a variable after writes that fail",
    "",
    "    Cell Array Variable Tests",
    "================================================================",
    "write_cell_2d_numeric         - Write a structure with real 2D numeric",
    "                                array to a matlab file. The class of the",
    "                                numeric array is set by the -c option or",
    "                                double if not set.",
    "write_cell_complex_2d_numeric - Write a structure with complex 2D numeric",
    "                                array to a matlab file. The class of the",
    "                                numeric array is set by the -c option or",
    "                                double if not set.",
    "write_cell_2d_logical         - Write a cell array with 2D logical array",
    "                                fields to a matlab file.",
    "write_empty_cell              - Write empty structure and structure with",
    "                                empty fields",
    "write_cell_empty_struct       - Write cell array with empty structure",
    "                                fields",
    "",
    "    Character Variable Tests",
    "================================================================",
    "write_char_1d            - Write a 1D character array.",
    "write_char_2d            - Write a 2D character array.",
    "write_char_unicode_1d    - Write a 1D Unicode character array.",
    "write_char_unicode_2d    - Write a 2D Unicode character array.",
    "write_char_utf8_1d       - Write a 1D UTF-8 character array.",
    "write_char_utf8_2d       - Write a 2D UTF-8 character array.",
    "",
    "    MAT File Tests",
    "================================================================",
    "copy                    - Copies one matlab file to another",
    "delete                  - Deletes a specific variable from a file",
    "directory               - Retrieves the list of variable names from a file",
    "read_truncated          - Reject an incomplete compressed variable",
    "open_truncated          - Reject an incomplete HDF5 file",
    "write_errors            - Report stream write and close errors",
    "readvar                 - Reads a specific variable from a file",
    "getstructfield          - Tests Mat_VarGetStructField getting fields from a",
    "                          structure",
    "readvarinfo             - Reads a variables header information only",
    "readslab                - Tests reading a part of a dataset",
    "writeinf                - Tests writing inf (Infinity) values",
    "writenan                - Tests writing NaN (Not A Number) values",
    "writeslab               - Tests writing a part of a dataset",
    "",
    "",
    "   Other Tests",
    "================================================================",
    "ind2sub - Calculates a set of subscripts from a linear index",
    "sub2ind - Calculates the linear index from subscript values",
    "",
    NULL};

static const char *helptest_copy[] = {
    "TEST: copy",
    "",
    "Usage: test_mat copy FILE",
    "",
    "Copies FILE to test_mat_copy.mat. With -a, the variables are written with Mat_VarWriteAppend",
    "(MAT7.3 only).",
    "",
    NULL};

static const char *helptest_delete[] = {"TEST: delete",
                                        "",
                                        "Usage: test_mat delete FILE variable_name",
                                        "",
                                        "Deletes variable_name from FILE",
                                        "",
                                        NULL};

static const char *helptest_directory[] = {"TEST: directory",
                                           "",
                                           "Usage: test_mat directory FILE",
                                           "",
                                           "Prints all variable names from FILE",
                                           "",
                                           NULL};

static const char *helptest_write_1d_numeric[] = {
    "TEST: write_1d_numeric",
    "",
    "Usage: test_mat write_1d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a 1d real",
    "numeric array of dimensions 50 containing the numbers from 1 to 50.",
    "the class of the variable is double, or set by the -c option. The",
    "MAT file is the default file version, or set by the -v option. If the",
    "MAT file is version 5, compression can be enabled using the -z option",
    "if built with zlib library. If the MAT file is version 7.3 and the -a",
    "option is set, the MAT file is created by appending the data in a loop.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = cast(1:50,classtype)';",
    "",
    NULL};

static const char *helptest_write_2d_numeric[] = {
    "TEST: write_2d_numeric",
    "",
    "Usage: test_mat write_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d real",
    "numeric array of dimensions 5x10 containing the numbers from 1 to 50.",
    "the class of the variable is double, or set by the -c option. The",
    "MAT file is the default file version, or set by the -v option. If the",
    "MAT file is version 5, compression can be enabled using the -z option",
    "if built with zlib library. If the MAT file is version 7.3 and the -a",
    "option is set, the MAT file is created by appending the data in a loop.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = cast(reshape(1:50,5,10),classtype);",
    "",
    NULL};

static const char *helptest_write_complex_1d_numeric[] = {
    "TEST: write_complex_1d_numeric",
    "",
    "Usage: test_mat write_complex_1d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a 1d complex",
    "numeric array of dimensions 50 containing the numbers from 1 to 50 in",
    "the real part, and the numbers 51:100 in the imaginary part. The class",
    "of the variable is double, or set by the -c option. The MAT file is the ",
    "default file version, or set by the -v option. If the MAT file is ",
    "version 5, compression can be enabled using the -z option if built with",
    "zlib library. If the MAT file is version 7.3 and the -a option is set, ",
    "the MAT file is created by appending the data in a loop.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = cast([1:50] + j*[51:100],classtype).';",
    "",
    NULL};

static const char *helptest_write_complex_2d_numeric[] = {
    "TEST: write_complex_2d_numeric",
    "",
    "Usage: test_mat write_complex_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d complex",
    "numeric array of dimensions 5x10 containing the numbers from 1 to 50 in",
    "the real part, and the numbers 51:100 in the imaginary part. The class",
    "of the variable is double, or set by the -c option. The MAT file is the ",
    "default file version, or set by the -v option. If the MAT file is ",
    "version 5, compression can be enabled using the -z option if built with",
    "zlib library. If the MAT file is version 7.3 and the -a option is set, ",
    "the MAT file is created by appending the data in a loop.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = cast(reshape((1:50) + j*(51:100),5,10),classtype);",
    "",
    NULL};

static const char *helptest_write_1d_logical[] = {
    "TEST: write_1d_logical",
    "",
    "Usage: test_mat write_1d_logical",
    "",
    "Writes several variables to a MAT file. The variables are 1d logical",
    "arrays. Variables l1, l2, l4, and l8 if 64-bit integers are available are",
    "the same except the logical source data are different integer sizes. The",
    "MAT file is the default file version, or set by the -v option. If the MAT",
    "file is version 5, compression can be enabled using the -z option if",
    "built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    l0 = false(0,1);",
    "    l1 = logical(mod(0:49,2))';",
    "    l2 = logical(mod(0:49,2))';",
    "    l4 = logical(mod(0:49,2))';",
    "    l8 = logical(mod(0:49,2))';",
    "",
    NULL};

static const char *helptest_write_2d_logical[] = {
    "TEST: write_2d_logical",
    "",
    "Usage: test_mat write_2d_logical",
    "",
    "Writes several variables to a MAT file. The variables are 2d logical",
    "arrays. Variables l1, l2, l4, and l8 if 64-bit integers are available are",
    "the same except the logical source data are different integer sizes. The",
    "MAT file is the default file version, or set by the -v option. If the MAT",
    "file is version 5, compression can be enabled using the -z option if",
    "built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    l0 = false(0,10);",
    "    l1 = logical(mod(reshape(0:49,5,10),2));",
    "    l2 = logical(mod(reshape(0:49,5,10),2));",
    "    l4 = logical(mod(reshape(0:49,5,10),2));",
    "    l8 = logical(mod(reshape(0:49,5,10),2));",
    "",
    NULL};

static const char *helptest_write_sparse[] = {
    "TEST: write_sparse",
    "",
    "Usage: test_mat write_sparse",
    "",
    "Writes a variable named sparse_matrix to a MAT file. The variable is a 2d",
    "real sparse array of dimensions 5x10. The class of the variable is",
    "double. The MAT file is the default file version, or set by the -v",
    "option. If the MAT file is version 5, compression can be enabled using",
    "the -z option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    sparse_matrix = zeros(5,10);",
    "    sparse_matrix(1:4:end,1:2:end) = 1;",
    "    sparse_matrix(2:4,2:2:end) = 1;",
    "    sparse_matrix = sparse_matrix.*reshape(1:50,5,10);",
    "    sparse_matrix = sparse(sparse_matrix);",
    "",
    NULL};

static const char *helptest_write_allzero_sparse[] = {
    "TEST: write_allzero_sparse",
    "",
    "Usage: test_mat write_allzero_sparse",
    "",
    "Writes a variable named sparse_matrix to a MAT file. The variable is a 2d",
    "real all-zero sparse array of dimensions 1x1. The class of the variable is",
    "double. The MAT file is the default file version, or set by the -v",
    "option. If the MAT file is version 5, compression can be enabled using",
    "the -z option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    sparse_matrix = zeros(5,10);",
    "    sparse_matrix = sparse(sparse_matrix);",
    "",
    NULL};

static const char *helptest_write_complex_sparse[] = {
    "TEST: write_complex_sparse",
    "",
    "Usage: test_mat write_complex_sparse",
    "",
    "Writes a variable named sparse_matrix to a MAT file. The variable is a 2d",
    "complex sparse array of dimensions 5x10. The class of the variable is",
    "double. The MAT file is the default file version, or set by the -v",
    "option. If the MAT file is version 5, compression can be enabled using",
    "the -z option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    sparse_matrix = zeros(5,10);",
    "    sparse_matrix(1:4:end,1:2:end) = 1;",
    "    sparse_matrix(2:4,2:2:end) = 1;",
    "    sparse_matrix = sparse_matrix.*reshape((1:50) + j*(51:100),5,10);",
    "    sparse_matrix = sparse(sparse_matrix);",
    "",
    NULL};

static const char *helptest_write_empty_2d_numeric[] = {
    "TEST: write_empty_2d_numeric",
    "",
    "Usage: test_mat write_empty_2d_numeric",
    "",
    "Writes an empty array named a to a MAT file. The class of the variable",
    "is double, or set by the -c option. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib",
    "library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = cast([],classtype);",
    "",
    NULL};

static const char *helptest_write_char_1d[] = {
    "TEST: write_char_1d",
    "",
    "Usage: test_mat write_char_1d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 1d character",
    "array of dimension 104. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = ['abcdefghijklmnopqrstuvwxyz' ...",
    "         'ABCDEFGHIJKLMNOPQRSTUVWXYZ' ...",
    "         '1234567890!@#$%^&*()-_=+`~' ...",
    "         '[{]}\\|;:''\",<.>/?          ']';",
    "",
    NULL};

static const char *helptest_write_char_2d[] = {
    "TEST: write_char_2d",
    "",
    "Usage: test_mat write_char_2d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d character",
    "array of dimensions 4x26. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = ['abcdefghijklmnopqrstuvwxyz';",
    "         'ABCDEFGHIJKLMNOPQRSTUVWXYZ';",
    "         '1234567890!@#$%^&*()-_=+`~';",
    "         '[{]}\\|;:''\",<.>/?          '];",
    "",
    NULL};

static const char *helptest_write_char_unicode_1d[] = {
    "TEST: write_char_unicode_1d",
    "",
    "Usage: test_mat write_char_unicode_1d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 1d character",
    "array of dimensions 8. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = char([1576,1580,1604,1740,273,105,7879,110])';",
    "",
    NULL};

static const char *helptest_write_char_unicode_2d[] = {
    "TEST: write_char_unicode_2d",
    "",
    "Usage: test_mat write_char_unicode_2d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d character",
    "array of dimensions 2x4. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = char([1576,1580,1604,1740;273,105,7879,110]);",
    "",
    NULL};

static const char *helptest_write_char_utf8_1d[] = {
    "TEST: write_char_utf8_1d",
    "",
    "Usage: test_mat write_char_utf8_1d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d character",
    "array of dimensions 8. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = uint8([216,168,216,172,217,132,219,140,196,145,105,225,187,135,110])';",
    "    a = native2unicode(a, 'UTF-8');",
    "",
    NULL};

static const char *helptest_write_char_utf8_2d[] = {
    "TEST: write_char_utf8_2d",
    "",
    "Usage: test_mat write_char_utf8_2d",
    "",
    "Writes a variable named a to a MAT file. The variable is a 2d character",
    "array of dimensions 2x4. The MAT file is the default file version, or",
    "set by the -v option. If the MAT file is version 5, compression can be",
    "enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = uint8([216,168,196,145,216,172,105,217,132,225,187,135,219,140,110]);",
    "    a = reshape(native2unicode(a, 'UTF-8'), 2, 4);",
    "",
    NULL};

static const char *helptest_readvar[] = {
    "TEST: readvar",
    "",
    "Usage: test_mat readvar FILE variable_name",
    "",
    "Reads variable_name from FILE and prints out its information and data",
    "if possible to the screen.",
    "",
    NULL};

static const char *helptest_write_struct_2d_numeric[] = {
    "TEST: write_struct_2d_numeric",
    "",
    "Usage: test_mat write_struct_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a structure",
    "array with 2d real numeric array fields. The class of the variable is",
    "double, or set by the -c option. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib ",
    "library. If the MAT file is version 7.3 and the -a option is set, ",
    "the MAT file is created by appending the data.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a(1).field1 = cast(reshape(1:12,3,4),classtype);",
    "    a(1).field2 = cast(reshape(13:24,3,4),classtype);",
    "    a(2).field1 = cast(reshape(25:36,3,4),classtype);",
    "    a(2).field2 = cast(reshape(37:48,3,4),classtype);",
    "",
    NULL};

static const char *helptest_write_struct_complex_2d_numeric[] = {
    "TEST: write_struct_complex_2d_numeric",
    "",
    "Usage: test_mat write_struct_complex_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a structure",
    "array with 2d complex numeric array fields. The class of the variable is",
    "double, or set by the -c option. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib ",
    "library. If the MAT file is version 7.3 and the -a option is set, ",
    "the MAT file is created by appending the data.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a(1).field1 = cast(reshape((1:12)+j*(51:62),3,4),classtype);",
    "    a(1).field2 = cast(reshape((13:24)+j*(63:74),3,4),classtype);",
    "    a(2).field1 = cast(reshape((25:36)+j*(75:86),3,4),classtype);",
    "    a(2).field2 = cast(reshape((37:48)+j*(87:98),3,4),classtype);",
    "",
    NULL};

static const char *helptest_write_struct_2d_logical[] = {
    "TEST: write_struct_2d_logical",
    "",
    "Usage: test_mat write_struct_2d_logical",
    "",
    "Writes a variable named a to a MAT file. The variable is a structure",
    "array with 2d logical array fields. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a(1).field1 = logical(mod(reshape(0:49,5,10),2));",
    "    a(1).field2 = ~a(1).field1;",
    "    a(2).field1 = false(0,5);",
    "    a(2).field2 = tril(true(5));",
    "",
    NULL};

static const char *helptest_write_struct_char[] = {
    "TEST: write_struct_char",
    "",
    "Usage: test_mat write_struct_char",
    "",
    "Writes a variable named a to a MAT file. The variable is a structure",
    "array with one character array. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a(1).field1 = [];",
    "    a(1).field2 = [];",
    "    a(2).field1 = [];",
    "    a(2).field2 = ['abcdefghijklmnopqrstuvwxyz';",
    "                   'ABCDEFGHIJKLMNOPQRSTUVWXYZ';",
    "                   '1234567890!@#$%^&*()-_=+`~';",
    "                   '[{]}\\|;:''\",<.>/?          '];",
    "",
    NULL};

static const char *helptest_write_after_failure[] = {
    "TEST: write_after_failure",
    "",
    "Usage: test_mat write_after_failure",
    "",
    "Writes a variable named a, then a cell array with unset elements and a variable of 4 GiB",
    "that both must fail, then a variable named b to the file test_write_after_failure.mat.",
    "a and b must be readable afterwards.",
    "",
    NULL};

static const char *helptest_write_empty_struct[] = {
    "TEST: write_empty_struct",
    "",
    "Usage: test_mat write_empty_struct",
    "",
    "Writes an empty structure to the file test_write_empty_struct.mat",
    "The MAT file is the default file version, or set by the -v option. If",
    "the MAT file is version 5, compression can be enabled using the -z",
    "option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    var1 = repmat(struct,0,1);",
    "    var2 = repmat(struct('field1',zeros(0,0),'field2',zeros(0,0)),0,1);",
    "    var3 = struct('field1',zeros(0,1),'field2',zeros(0,1));",
    "    var4(1).field1 = zeros(0,1);",
    "    var4(1).field2 = repmat(' ',0,1);",
    "    var4(2).field1 = repmat(struct,0,1);",
    "    var4(2).field2 = repmat({zeros(0,0)},0,1);",
    "",
    NULL};

static const char *helptest_write_cell_2d_numeric[] = {
    "TEST: write_cell_2d_numeric",
    "",
    "Usage: test_mat write_cell_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a cell array",
    "with 2d real numeric array fields. The class of the variable is",
    "double, or set by the -c option. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = {cast(reshape(1:12,3,4),classtype);",
    "         cast(reshape(13:24,3,4),classtype);",
    "         cast(reshape(25:36,3,4),classtype);",
    "         cast(reshape(37:48,3,4),classtype);}",
    "",
    NULL};

static const char *helptest_write_cell_complex_2d_numeric[] = {
    "TEST: write_cell_complex_2d_numeric",
    "",
    "Usage: test_mat write_cell_complex_2d_numeric",
    "",
    "Writes a variable named a to a MAT file. The variable is a cell array",
    "with 2d complex numeric array fields. The class of the variable is",
    "double, or set by the -c option. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    classtype = 'double';",
    "    a = {cast(reshape((1:12)+j*(51:62),3,4),classtype);",
    "         cast(reshape((13:24)+j*(63:74),3,4),classtype);",
    "         cast(reshape((25:36)+j*(75:86),3,4),classtype);",
    "         cast(reshape((37:48)+j*(87:98),3,4),classtype);}",
    "",
    NULL};

static const char *helptest_write_cell_2d_logical[] = {
    "TEST: write_cell_2d_logical",
    "",
    "Usage: test_mat write_cell_2d_logical",
    "",
    "Writes a variable named a to a MAT file. The variable is a cell array",
    "with 2d logical array fields. The MAT file is the default file",
    "version, or set by the -v option. If the MAT file is version 5,",
    "compression can be enabled using the -z option if built with zlib library",
    "",
    "MATLAB code to generate expected data",
    "",
    "    a = {reshape((1:12),3,4);reshape((13:24),3,4);...",
    "         reshape((25:36),3,4);reshape((37:48),3,4);}",
    "",
    NULL};

static const char *helptest_write_empty_cell[] = {
    "TEST: write_empty_cell",
    "",
    "Usage: test_mat write_empty_cell",
    "",
    "Writes an empty cell array to the file test_write_empty_cell.mat",
    "The MAT file is the default file version, or set by the -v option. If",
    "the MAT file is version 5, compression can be enabled using the -z",
    "option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    var1 = cell(0,1);",
    "    var2 = {zeros(0,1);zeros(0,1)};",
    "",
    NULL};

static const char *helptest_write_cell_empty_struct[] = {
    "TEST: write_cell_empty_struct",
    "",
    "Usage: test_mat write_cell_empty_struct",
    "",
    "Writes a cell array with empty structure fields",
    "to the file test_write_cell_empty_struct.mat",
    "The MAT file is the default file version, or set by the -v option. If",
    "the MAT file is version 5, compression can be enabled using the -z",
    "option if built with zlib library.",
    "",
    "MATLAB code to generate expected data",
    "",
    "    var1{1,1} = struct('field1',[51.,52.;53.,54.],...",
    "                       'field2',[],'field3',[]);",
    "    var1{1,2} = var1{1,1};",
    "    var1{1,3} = var1{1,1};",
    "",
    NULL};

static const char *helptest_getstructfield[] = {
    "TEST: getstructfield",
    "",
    "Usage: test_mat getstructfield FILE structure field",
    "",
    "Tests the Mat_GetStructField function by reading fields from",
    "a structure. FILE is the name of the input file containing a Matlab",
    "structure named structure_name and either the field name or",
    "1-relative field index. i.e. to read the data field of the structure",
    "created by the write_struct test, use:",
    "  test_mat getstructfield test_mat_write_struct.mat structure data",
    "OR",
    "  test_mat getstructfield test_mat_write_struct.mat structure 1",
    "",
    NULL};

static const char *helptest_readvarinfo[] = {
    "TEST: readvarinfo",
    "",
    "Usage: test_mat readvarinfo FILE variable_name",
    "",
    "Reads information for variable_name from FILE and prints it out",
    "",
    NULL};

static const char *helptest_readslab[] = {
    "TEST: readslab",
    "",
    "Usage: test_mat readslab FILE variable_name",
    "",
    "Reads the corner points of the variable variable_name from file FILE and",
    "prints them out.  variable_name should be a double-precision 2-D array",
    "",
    NULL};

static const char *helptest_writenan[] = {
    "TEST: writenan",
    "",
    "Usage: test_mat writenan",
    "",
    "Writes to the file test_writenan.mat a 5x5 double precision matrix",
    "with NaN's down the diagonal.",
    "",
    NULL};

static const char *helptest_writeinf[] = {
    "TEST: writeinf",
    "",
    "Usage: test_mat writeinf",
    "",
    "Writes to the file test_writeinf.mat a 5x5 double precision matrix",
    "with Inf's down the diagonal.",
    "",
    NULL};

static const char *helptest_sub2ind[] = {
    "TEST: sub2ind",
    "",
    "Usage: test_mat sub2ind",
    "",
    "Calculates a linear (single) index from a set of subscript indeces.",
    "The size of the array used is [256,256,124].  The 1-relative indeces",
    "are (233,74,1).  Therefore, the calculated 0-relative linear index",
    "should be 18920.",
    "",
    NULL};

static const char *helptest_ind2sub[] = {
    "TEST: ind2sub",
    "",
    "Usage: test_mat ind2sub",
    "",
    "Calculates a set of subscript indeces from a linear (single) index.",
    "The size of the array used is [256,256,124].  The 1-relative linear",
    "index used is 18921.  Therefore, the calculated subscripts should be",
    "(233,74,1).",
    "",
    NULL};

static MATIO_NORETURN void
help_test(const char *test)
{
    if ( !strcmp(test, "copy") )
        Mat_Help(helptest_copy);
    if ( !strcmp(test, "delete") )
        Mat_Help(helptest_delete);
    if ( !strcmp(test, "directory") )
        Mat_Help(helptest_directory);
    else if ( !strcmp(test, "readvar") )
        Mat_Help(helptest_readvar);
    else if ( !strcmp(test, "readvarinfo") )
        Mat_Help(helptest_readvarinfo);
    else if ( !strcmp(test, "readslab") )
        Mat_Help(helptest_readslab);
    else if ( !strcmp(test, "write_1d_numeric") )
        Mat_Help(helptest_write_1d_numeric);
    else if ( !strcmp(test, "write_2d_numeric") )
        Mat_Help(helptest_write_2d_numeric);
    else if ( !strcmp(test, "write_complex_1d_numeric") )
        Mat_Help(helptest_write_complex_1d_numeric);
    else if ( !strcmp(test, "write_complex_2d_numeric") )
        Mat_Help(helptest_write_complex_2d_numeric);
    else if ( !strcmp(test, "write_1d_logical") )
        Mat_Help(helptest_write_1d_logical);
    else if ( !strcmp(test, "write_2d_logical") )
        Mat_Help(helptest_write_2d_logical);
    else if ( !strcmp(test, "write_sparse") )
        Mat_Help(helptest_write_sparse);
    else if ( !strcmp(test, "write_complex_sparse") )
        Mat_Help(helptest_write_complex_sparse);
    else if ( !strcmp(test, "write_allzero_sparse") )
        Mat_Help(helptest_write_allzero_sparse);
    else if ( !strcmp(test, "write_empty_2d_numeric") )
        Mat_Help(helptest_write_empty_2d_numeric);
    else if ( !strcmp(test, "write_char_1d") )
        Mat_Help(helptest_write_char_1d);
    else if ( !strcmp(test, "write_char_2d") )
        Mat_Help(helptest_write_char_2d);
    else if ( !strcmp(test, "write_char_unicode_1d") )
        Mat_Help(helptest_write_char_unicode_1d);
    else if ( !strcmp(test, "write_char_unicode_2d") )
        Mat_Help(helptest_write_char_unicode_2d);
    else if ( !strcmp(test, "write_char_utf8_1d") )
        Mat_Help(helptest_write_char_utf8_1d);
    else if ( !strcmp(test, "write_char_utf8_2d") )
        Mat_Help(helptest_write_char_utf8_2d);
    else if ( !strcmp(test, "write_struct_2d_numeric") )
        Mat_Help(helptest_write_struct_2d_numeric);
    else if ( !strcmp(test, "write_struct_complex_2d_numeric") )
        Mat_Help(helptest_write_struct_complex_2d_numeric);
    else if ( !strcmp(test, "write_struct_2d_logical") )
        Mat_Help(helptest_write_struct_2d_logical);
    else if ( !strcmp(test, "write_struct_char") )
        Mat_Help(helptest_write_struct_char);
    else if ( !strcmp(test, "write_empty_struct") )
        Mat_Help(helptest_write_empty_struct);
    else if ( !strcmp(test, "write_after_failure") )
        Mat_Help(helptest_write_after_failure);
    else if ( !strcmp(test, "write_cell_2d_numeric") )
        Mat_Help(helptest_write_cell_2d_numeric);
    else if ( !strcmp(test, "write_cell_complex_2d_numeric") )
        Mat_Help(helptest_write_cell_complex_2d_numeric);
    else if ( !strcmp(test, "write_cell_2d_logical") )
        Mat_Help(helptest_write_cell_2d_logical);
    else if ( !strcmp(test, "write_empty_cell") )
        Mat_Help(helptest_write_empty_cell);
    else if ( !strcmp(test, "write_cell_empty_struct") )
        Mat_Help(helptest_write_cell_empty_struct);
    else if ( !strcmp(test, "writeinf") )
        Mat_Help(helptest_writeinf);
    else if ( !strcmp(test, "writenan") )
        Mat_Help(helptest_writenan);
    else if ( !strcmp(test, "getstructfield") )
        Mat_Help(helptest_getstructfield);
    else if ( !strcmp(test, "ind2sub") )
        Mat_Help(helptest_ind2sub);
    else if ( !strcmp(test, "sub2ind") )
        Mat_Help(helptest_sub2ind);
    else
        exit(EXIT_FAILURE);
}

static void
redirect_output(const char *output)
{
    if ( output != NULL )
        if ( freopen(output, "w", stdout) == NULL )
            fprintf(stderr, "Unable to open %s for writing. Using stdout instead.", output);
}

static int
test_write_logical(const char *output_name, int rank, const size_t *dims)
{
    int err = 0, i;
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t l8[50];
#endif
    mat_uint32_t l4[50];
    mat_uint16_t l2[50];
    mat_uint8_t l1[50];
    mat_t *mat;
    matvar_t *matvar;

    if ( rank != 1 && rank != 2 )
        return 1;

    for ( i = 0; i < 50; i++ ) {
        l1[i] = i % 2;
        l2[i] = i % 2;
        l4[i] = i % 2;
#ifdef HAVE_MAT_UINT64_T
        l8[i] = i % 2;
#endif
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

#ifdef HAVE_MAT_UINT64_T
    matvar = Mat_VarCreate("l8", MAT_C_UINT64, MAT_T_UINT64, rank, dims, l8, MAT_F_LOGICAL);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);
#endif
    matvar = Mat_VarCreate("l4", MAT_C_UINT32, MAT_T_UINT32, rank, dims, l4, MAT_F_LOGICAL);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);
    matvar = Mat_VarCreate("l2", MAT_C_UINT16, MAT_T_UINT16, rank, dims, l2, MAT_F_LOGICAL);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);
    matvar = Mat_VarCreate("l1", MAT_C_UINT8, MAT_T_UINT8, rank, dims, l1, MAT_F_LOGICAL);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);
    {
        size_t zero_dims[2] = {0, 0};
        memcpy(zero_dims, dims, rank * sizeof(size_t));
        zero_dims[0] = 0;
        matvar =
            Mat_VarCreate("l0", MAT_C_UINT8, MAT_T_UINT8, rank, zero_dims, NULL, MAT_F_LOGICAL);
        if ( Mat_VarWrite(mat, matvar, compression) )
            err++;
        Mat_VarFree(matvar);
    }
    Mat_Close(mat);

    return err;
}

static int
test_write_1d_logical(const char *output_name)
{
    const size_t dims[1] = {50};
    return test_write_logical(output_name, 1, dims);
}

static int
test_write_2d_logical(const char *output_name)
{
    const size_t dims[2] = {5, 10};
    return test_write_logical(output_name, 2, dims);
}

static int
test_write_numeric(enum matio_classes matvar_class, const char *output_name, int dim_append,
                   int rank, const size_t *dims)
{
    int err = 0, i;
    double d[50];
    float f[50];
    mat_int32_t i32[50];
    mat_uint32_t ui32[50];
    mat_int16_t i16[50];
    mat_uint16_t ui16[50];
    mat_int8_t i8[50];
    mat_uint8_t ui8[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64[50];
#endif
    mat_t *mat;
    matvar_t *matvar;

    if ( rank != 1 && rank != 2 )
        return 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat )
        return 1;

    if ( MAT_ACC_RDWR != Mat_GetFileAccessMode(mat) ) {
        Mat_Close(mat);
        return 1;
    }

    for ( i = 0; i < 50; i++ ) {
        d[i] = i + 1;
        f[i] = (float)(i + 1);
        i32[i] = i + 1;
        ui32[i] = i + 1;
        i16[i] = i + 1;
        ui16[i] = i + 1;
        i8[i] = i + 1;
        ui8[i] = i + 1;
#ifdef HAVE_MAT_INT64_T
        i64[i] = i + 1;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64[i] = i + 1;
#endif
    }

    if ( 0 == dim_append ) {
        switch ( matvar_class ) {
            case MAT_C_DOUBLE:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_DOUBLE, rank, dims, d, 0);
                break;
            case MAT_C_SINGLE:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_SINGLE, rank, dims, f, 0);
                break;
#ifdef HAVE_MAT_INT64_T
            case MAT_C_INT64:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_INT64, rank, dims, i64, 0);
                break;
#endif
#ifdef HAVE_MAT_UINT64_T
            case MAT_C_UINT64:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT64, rank, dims, ui64, 0);
                break;
#endif
            case MAT_C_INT32:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_INT32, rank, dims, i32, 0);
                break;
            case MAT_C_UINT32:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT32, rank, dims, ui32, 0);
                break;
            case MAT_C_INT16:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_INT16, rank, dims, i16, 0);
                break;
            case MAT_C_UINT16:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT16, rank, dims, ui16, 0);
                break;
            case MAT_C_INT8:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_INT8, rank, dims, i8, 0);
                break;
            case MAT_C_UINT8:
                matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT8, rank, dims, ui8, 0);
                break;
            default:
                Mat_Close(mat);
                return 1;
        }
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
    } else {
        if ( 1 == dim_append && 2 == rank ) {
            for ( i = 0; i < 5; i++ ) {
                int j;
                int k = i + 1;
                for ( j = 0; j < 10; j++ ) {
                    d[i * 10 + j] = k;
                    f[i * 10 + j] = (float)k;
                    i32[i * 10 + j] = k;
                    ui32[i * 10 + j] = k;
                    i16[i * 10 + j] = k;
                    ui16[i * 10 + j] = k;
                    i8[i * 10 + j] = k;
                    ui8[i * 10 + j] = k;
#ifdef HAVE_MAT_INT64_T
                    i64[i * 10 + j] = k;
#endif
#ifdef HAVE_MAT_UINT64_T
                    ui64[i * 10 + j] = k;
#endif
                    k += 5;
                }
            }
        }

        for ( i = 0; i < 5; i++ ) {
            switch ( matvar_class ) {
                case MAT_C_DOUBLE:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_DOUBLE, rank, dims, &d[10 * i], 0);
                    break;
                case MAT_C_SINGLE:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_SINGLE, rank, dims, &f[10 * i], 0);
                    break;
#ifdef HAVE_MAT_INT64_T
                case MAT_C_INT64:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_INT64, rank, dims, &i64[10 * i], 0);
                    break;
#endif
#ifdef HAVE_MAT_UINT64_T
                case MAT_C_UINT64:
                    matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT64, rank, dims,
                                           &ui64[10 * i], 0);
                    break;
#endif
                case MAT_C_INT32:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_INT32, rank, dims, &i32[10 * i], 0);
                    break;
                case MAT_C_UINT32:
                    matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT32, rank, dims,
                                           &ui32[10 * i], 0);
                    break;
                case MAT_C_INT16:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_INT16, rank, dims, &i16[10 * i], 0);
                    break;
                case MAT_C_UINT16:
                    matvar = Mat_VarCreate("a", matvar_class, MAT_T_UINT16, rank, dims,
                                           &ui16[10 * i], 0);
                    break;
                case MAT_C_INT8:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_INT8, rank, dims, &i8[10 * i], 0);
                    break;
                case MAT_C_UINT8:
                    matvar =
                        Mat_VarCreate("a", matvar_class, MAT_T_UINT8, rank, dims, &ui8[10 * i], 0);
                    break;
                default:
                    Mat_Close(mat);
                    return 1;
            }
            if ( Mat_VarWriteAppend(mat, matvar, compression, dim_append) )
                err++;
        }
    }

    Mat_Close(mat);

    return err;
}

static int
test_write_1d_numeric(enum matio_classes matvar_class, const char *output_name, int dim_append)
{
    size_t dims[1];
    if ( 0 == dim_append ) {
        dims[0] = 50;
    } else if ( 1 == dim_append ) {
        dims[0] = 10;
    } else {
        return 1;
    }
    return test_write_numeric(matvar_class, output_name, dim_append, 1, dims);
}

static int
test_write_2d_numeric(enum matio_classes matvar_class, const char *output_name, int dim_append)
{
    size_t dims[2];
    if ( 0 == dim_append ) {
        dims[0] = 5;
        dims[1] = 10;
    } else if ( 1 == dim_append ) {
        dims[0] = 1;
        dims[1] = 10;
    } else if ( 2 == dim_append ) {
        dims[0] = 5;
        dims[1] = 2;
    } else {
        return 1;
    }
    return test_write_numeric(matvar_class, output_name, dim_append, 2, dims);
}

static int
test_write_complex_numeric(enum matio_classes matvar_class, const char *output_name, int dim_append,
                           int rank, const size_t *dims)
{
    int err = 0, i;
    double d_real[50], d_imag[50];
    float f_real[50], f_imag[50];
    mat_int32_t i32_real[50], i32_imag[50];
    mat_uint32_t ui32_real[50], ui32_imag[50];
    mat_int16_t i16_real[50], i16_imag[50];
    mat_uint16_t ui16_real[50], ui16_imag[50];
    mat_int8_t i8_real[50], i8_imag[50];
    mat_uint8_t ui8_real[50], ui8_imag[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64_real[50], i64_imag[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64_real[50], ui64_imag[50];
#endif
    mat_complex_split_t z = {NULL, NULL};
    mat_t *mat;
    matvar_t *matvar;
    enum matio_types matvar_datatype = MAT_T_UNKNOWN;

    if ( rank != 1 && rank != 2 )
        return 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat )
        return 1;

    if ( MAT_ACC_RDWR != Mat_GetFileAccessMode(mat) ) {
        Mat_Close(mat);
        return 1;
    }

    for ( i = 0; i < 50; i++ ) {
        d_real[i] = i + 1;
        d_imag[i] = i + 51;
        f_real[i] = (float)(i + 1);
        f_imag[i] = (float)(i + 51);
        i32_real[i] = i + 1;
        i32_imag[i] = i + 51;
        ui32_real[i] = i + 1;
        ui32_imag[i] = i + 51;
        i16_real[i] = i + 1;
        i16_imag[i] = i + 51;
        ui16_real[i] = i + 1;
        ui16_imag[i] = i + 51;
        i8_real[i] = i + 1;
        i8_imag[i] = i + 51;
        ui8_real[i] = i + 1;
        ui8_imag[i] = i + 51;
#ifdef HAVE_MAT_INT64_T
        i64_real[i] = i + 1;
        i64_imag[i] = i + 51;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64_real[i] = i + 1;
        ui64_imag[i] = i + 51;
#endif
    }

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            z.Re = d_real;
            z.Im = d_imag;
            matvar_datatype = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            z.Re = f_real;
            z.Im = f_imag;
            matvar_datatype = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            z.Re = i64_real;
            z.Im = i64_imag;
            matvar_datatype = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            z.Re = ui64_real;
            z.Im = ui64_imag;
            matvar_datatype = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            z.Re = i32_real;
            z.Im = i32_imag;
            matvar_datatype = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            z.Re = ui32_real;
            z.Im = ui32_imag;
            matvar_datatype = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            z.Re = i16_real;
            z.Im = i16_imag;
            matvar_datatype = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            z.Re = ui16_real;
            z.Im = ui16_imag;
            matvar_datatype = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            z.Re = i8_real;
            z.Im = i8_imag;
            matvar_datatype = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            z.Re = ui8_real;
            z.Im = ui8_imag;
            matvar_datatype = MAT_T_UINT8;
            break;
        default:
            Mat_Close(mat);
            return 1;
    }

    if ( 0 == dim_append ) {
        matvar = Mat_VarCreate("a", matvar_class, matvar_datatype, rank, dims, &z, MAT_F_COMPLEX);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
    } else {
        if ( 1 == dim_append && 2 == rank ) {
            for ( i = 0; i < 5; i++ ) {
                int j;
                int k = i + 1;
                for ( j = 0; j < 10; j++ ) {
                    d_real[i * 10 + j] = k;
                    d_imag[i * 10 + j] = k + 50;
                    f_real[i * 10 + j] = (float)k;
                    f_imag[i * 10 + j] = (float)(k + 50);
                    i32_real[i * 10 + j] = k;
                    i32_imag[i * 10 + j] = k + 50;
                    ui32_real[i * 10 + j] = k;
                    ui32_imag[i * 10 + j] = k + 50;
                    i16_real[i * 10 + j] = k;
                    i16_imag[i * 10 + j] = k + 50;
                    ui16_real[i * 10 + j] = k;
                    ui16_imag[i * 10 + j] = k + 50;
                    i8_real[i * 10 + j] = k;
                    i8_imag[i * 10 + j] = k + 50;
                    ui8_real[i * 10 + j] = k;
                    ui8_imag[i * 10 + j] = k + 50;
#ifdef HAVE_MAT_INT64_T
                    i64_real[i * 10 + j] = k;
                    i64_imag[i * 10 + j] = k + 50;
#endif
#ifdef HAVE_MAT_UINT64_T
                    ui64_real[i * 10 + j] = k;
                    ui64_imag[i * 10 + j] = k + 50;
#endif
                    k += 5;
                }
            }
        }

        for ( i = 0; i < 5; i++ ) {
            switch ( matvar_class ) {
                case MAT_C_DOUBLE:
                    z.Re = &d_real[10 * i];
                    z.Im = &d_imag[10 * i];
                    break;
                case MAT_C_SINGLE:
                    z.Re = &f_real[10 * i];
                    z.Im = &f_imag[10 * i];
                    break;
#ifdef HAVE_MAT_INT64_T
                case MAT_C_INT64:
                    z.Re = &i64_real[10 * i];
                    z.Im = &i64_imag[10 * i];
                    break;
#endif
#ifdef HAVE_MAT_UINT64_T
                case MAT_C_UINT64:
                    z.Re = &ui64_real[10 * i];
                    z.Im = &ui64_imag[10 * i];
                    break;
#endif
                case MAT_C_INT32:
                    z.Re = &i32_real[10 * i];
                    z.Im = &i32_imag[10 * i];
                    break;
                case MAT_C_UINT32:
                    z.Re = &ui32_real[10 * i];
                    z.Im = &ui32_imag[10 * i];
                    break;
                case MAT_C_INT16:
                    z.Re = &i16_real[10 * i];
                    z.Im = &i16_imag[10 * i];
                    break;
                case MAT_C_UINT16:
                    z.Re = &ui16_real[10 * i];
                    z.Im = &ui16_imag[10 * i];
                    break;
                case MAT_C_INT8:
                    z.Re = &i8_real[10 * i];
                    z.Im = &i8_imag[10 * i];
                    break;
                case MAT_C_UINT8:
                    z.Re = &ui8_real[10 * i];
                    z.Im = &ui8_imag[10 * i];
                    break;
                default:
                    Mat_Close(mat);
                    return 1;
            }

            matvar =
                Mat_VarCreate("a", matvar_class, matvar_datatype, rank, dims, &z, MAT_F_COMPLEX);
            if ( Mat_VarWriteAppend(mat, matvar, compression, dim_append) )
                err++;
            Mat_VarFree(matvar);
        }
    }

    Mat_Close(mat);

    return err;
}

static int
test_write_complex_1d_numeric(enum matio_classes matvar_class, const char *output_name,
                              int dim_append)
{
    size_t dims[1];
    if ( 0 == dim_append ) {
        dims[0] = 50;
    } else if ( 1 == dim_append ) {
        dims[0] = 10;
    } else {
        return 1;
    }
    return test_write_complex_numeric(matvar_class, output_name, dim_append, 1, dims);
}

static int
test_write_complex_2d_numeric(enum matio_classes matvar_class, const char *output_name,
                              int dim_append)
{
    size_t dims[2];
    if ( 0 == dim_append ) {
        dims[0] = 5;
        dims[1] = 10;
    } else if ( 1 == dim_append ) {
        dims[0] = 1;
        dims[1] = 10;
    } else if ( 2 == dim_append ) {
        dims[0] = 5;
        dims[1] = 2;
    } else {
        return 1;
    }
    return test_write_complex_numeric(matvar_class, output_name, dim_append, 2, dims);
}

static int
test_write_empty_2d_numeric(enum matio_classes matvar_class, const char *output_name)
{
    int err = 0;
    mat_t *mat;
    const size_t dims[2] = {0, 10};
    enum matio_types matvar_datatype = MAT_T_UNKNOWN;

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            matvar_datatype = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            matvar_datatype = MAT_T_SINGLE;
            break;
        case MAT_C_INT64:
            matvar_datatype = MAT_T_INT64;
            break;
        case MAT_C_UINT64:
            matvar_datatype = MAT_T_UINT64;
            break;
        case MAT_C_INT32:
            matvar_datatype = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            matvar_datatype = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            matvar_datatype = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            matvar_datatype = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            matvar_datatype = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            matvar_datatype = MAT_T_UINT8;
            break;
        default:
            return 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat != NULL ) {
        matvar_t *matvar = Mat_VarCreate("empty", matvar_class, matvar_datatype, 2, dims, NULL, 0);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }

    return err;
}

static int
test_write_char(const char *output_name, int rank, const size_t *dims)
{
    int err = 0;
    mat_t *mat;

    if ( rank != 1 && rank != 2 )
        return 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const char *str =
            "aA1[bB2{cC3]dD4}eE5\\fF6|gG7;hH8:iI9'jJ0\"kK!,lL@<"
            "mM#.nN$>oO%/pP^?qQ& rR* sS( tT) uU- vV_ wW= xX+ yY` zZ~ ";
        matvar_t *matvar = Mat_VarCreate("a", MAT_C_CHAR, MAT_T_UINT8, rank, dims, (void *)str,
                                         MAT_F_DONT_COPY_DATA);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_char_1d(const char *output_name)
{
    const size_t dims[1] = {104};
    int err = 0;

    mat_t *mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const char *str =
            "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
            "1234567890!@#$%^&*()-_=+`~[{]}\\|;:'\",<.>/?          ";
        matvar_t *matvar =
            Mat_VarCreate("a", MAT_C_CHAR, MAT_T_UINT8, 1, dims, (void *)str, MAT_F_DONT_COPY_DATA);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_char_2d(const char *output_name)
{
    const size_t dims[2] = {4, 26};
    int err = 0;

    mat_t *mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const char *str =
            "aA1[bB2{cC3]dD4}eE5\\fF6|gG7;hH8:iI9'jJ0\"kK!,lL@<"
            "mM#.nN$>oO%/pP^?qQ& rR* sS( tT) uU- vV_ wW= xX+ yY` zZ~ ";
        matvar_t *matvar =
            Mat_VarCreate("a", MAT_C_CHAR, MAT_T_UINT8, 2, dims, (void *)str, MAT_F_DONT_COPY_DATA);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_char_unicode(const char *output_name, int rank, const size_t *dims)
{
    const mat_uint16_t str1[] = {1576, 1580, 1604, 1740, 273, 105, 7879, 110};
    const mat_uint16_t str2[] = {1576, 273, 1580, 105, 1604, 7879, 1740, 110};
    int err = 0;
    mat_t *mat;

    if ( rank != 1 && rank != 2 )
        return 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const void *str = 1 == rank ? str1 : str2;
        matvar_t *matvar =
            Mat_VarCreate("a", MAT_C_CHAR, MAT_T_UTF16, rank, dims, str, MAT_F_DONT_COPY_DATA);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_char_unicode_1d(const char *output_name)
{
    const size_t dims[1] = {8};
    return test_write_char_unicode(output_name, 1, dims);
}

static int
test_write_char_unicode_2d(const char *output_name)
{
    const size_t dims[2] = {2, 4};
    return test_write_char_unicode(output_name, 2, dims);
}

static int
test_write_char_utf8(const char *output_name, int rank, const size_t *dims)
{
    const mat_uint8_t str1[] = {216, 168, 216, 172, 217, 132, 219, 140,
                                196, 145, 105, 225, 187, 135, 110};
    const mat_uint8_t str2[] = {216, 168, 196, 145, 216, 172, 105, 217,
                                132, 225, 187, 135, 219, 140, 110};
    int err = 0;
    mat_t *mat;

    if ( rank != 1 && rank != 2 )
        return 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const void *str = 1 == rank ? str1 : str2;
        matvar_t *matvar =
            Mat_VarCreate("a", MAT_C_CHAR, MAT_T_UTF8, rank, dims, str, MAT_F_DONT_COPY_DATA);
        err = Mat_VarWrite(mat, matvar, compression);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_char_utf8_1d(const char *output_name)
{
    const size_t dims[1] = {8};
    return test_write_char_utf8(output_name, 1, dims);
}

static int
test_write_char_utf8_2d(const char *output_name)
{
    const size_t dims[2] = {2, 4};
    return test_write_char_utf8(output_name, 2, dims);
}

static int
write_prefix(const char *output_name, const unsigned char *buffer, size_t length)
{
    FILE *fp = fopen(output_name, "wb");
    int err;
    if ( NULL == fp )
        return 1;
    err = fwrite(buffer, 1, length, fp) != length;
    err |= fclose(fp);
    return err;
}

static int
test_read_truncated(const char *output_name, int kind, size_t count)
{
    size_t dims[2], i, length;
    double values[8192];
    unsigned char buffer[sizeof(values) + 512], actual[sizeof(buffer)];
    mat_t *mat;
    matvar_t *matvar, *child;
    const char *fields[] = {"field"};
    size_t one[2] = {1, 1};
    FILE *fp;
    int err;

    dims[0] = count;
    dims[1] = 1;
    for ( i = 0; i < count; i++ )
        values[i] = (double)i + 1;
    mat = Mat_CreateVer(output_name, NULL, MAT_FT_MAT5);
    if ( NULL == mat )
        return 1;
    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, values, 0);
    if ( kind ) {
        child = matvar;
        matvar = kind == 1 ? Mat_VarCreateStruct("a", 2, one, fields, 1)
                           : Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, one, NULL, 0);
        if ( kind == 1 )
            Mat_VarSetStructFieldByIndex(matvar, 0, 0, child);
        else
            Mat_VarSetCell(matvar, 0, child);
    }
    err = Mat_VarWrite(mat, matvar, MAT_COMPRESSION_ZLIB);
    Mat_VarFree(matvar);
    err |= Mat_Close(mat);
    if ( err )
        return 1;

    /* Keep a prefix of the file, as an interrupted copy would. */
    fp = fopen(output_name, "rb");
    if ( NULL == fp )
        return 1;
    length = fread(buffer, 1, sizeof(buffer), fp);
    err = ferror(fp) || !feof(fp);
    err |= fclose(fp);
    if ( err || length < 256 )
        return 1;
    length = length / 10 * 9;
    if ( write_prefix(output_name, buffer, length) )
        return 1;

    mat = Mat_Open(output_name, MAT_ACC_RDONLY);
    if ( NULL == mat )
        return 1;
    matvar = Mat_VarReadInfo(mat, "a");
    err = NULL == matvar ||
          Mat_VarReadDataAll(mat, matvar) != (kind ? MATIO_E_NO_ERROR : MATIO_E_GENERIC_READ_ERROR);
    if ( kind && NULL != matvar ) {
        child = kind == 1 ? Mat_VarGetStructFieldByIndex(matvar, 0, 0) : Mat_VarGetCell(matvar, 0);
        err |= NULL == child || NULL == child->data;
    }
    Mat_VarFree(matvar);
    Mat_Close(mat);
    if ( err )
        return 1;

    if ( kind )
        return 0;
    mat = Mat_Open(output_name, MAT_ACC_RDWR);
    if ( NULL == mat )
        return 1;
    err = Mat_VarDelete(mat, "b") == MATIO_E_NO_ERROR;
    err |= Mat_Close(mat);
    fp = fopen(output_name, "rb");
    if ( NULL == fp )
        return 1;
    err |= fread(actual, 1, sizeof(actual), fp) != length || memcmp(buffer, actual, length) != 0;
    err |= fclose(fp);
    if ( err )
        return err;

    /* Removing the incomplete variable does not require reading its data. */
    mat = Mat_Open(output_name, MAT_ACC_RDWR);
    if ( NULL == mat )
        return 1;
    err = Mat_VarDelete(mat, "a");
    err |= Mat_Close(mat);
    mat = Mat_Open(output_name, MAT_ACC_RDONLY);
    if ( NULL == mat )
        return 1;
    matvar = Mat_VarReadNextInfo(mat);
    err |= NULL != matvar;
    Mat_VarFree(matvar);
    err |= Mat_Close(mat);
    return err;
}

static int
test_open_truncated(const char *output_name)
{
    mat_t *mat;
    matvar_t *matvar;
    size_t dims[2] = {1024, 1}, n;
    double values[1024] = {1};
    unsigned char buffer[512];
    FILE *fp;
    int err;

    mat = Mat_CreateVer(output_name, NULL, MAT_FT_MAT73);
    if ( NULL == mat )
        return 1;
    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, values, 0);
    err = Mat_VarWrite(mat, matvar, MAT_COMPRESSION_NONE);
    Mat_VarFree(matvar);
    err |= Mat_Close(mat);
    if ( err )
        return 1;
    fp = fopen(output_name, "rb");
    if ( NULL == fp )
        return 1;
    n = fread(buffer, 1, sizeof(buffer), fp);
    err = fclose(fp);
    if ( n != sizeof(buffer) || err )
        return 1;
    if ( write_prefix(output_name, buffer, n) )
        return 1;
    mat = Mat_Open(output_name, MAT_ACC_RDONLY);
    if ( NULL != mat ) {
        Mat_Close(mat);
        return 1;
    }
    mat = Mat_Open(output_name, MAT_ACC_RDWR);
    if ( NULL != mat ) {
        Mat_Close(mat);
        return 1;
    }
    return 0;
}

static int
test_write_errors(const char *output_name)
{
    size_t dims[2] = {1024, 1};
    double values[1024] = {1};
    mat_t *mat;
    matvar_t *matvar;
    int err, write_err, close_err;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( NULL == mat )
        return 1;
    err = Mat_Close(mat);
    if ( err )
        return 1;
    mat = Mat_Open(output_name, MAT_ACC_RDONLY);
    if ( NULL == mat )
        return 1;
    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, values, 0);
    write_err = Mat_VarWrite(mat, matvar, compression);
    Mat_VarFree(matvar);
    close_err = Mat_Close(mat);
    return write_err != MATIO_E_GENERIC_WRITE_ERROR ||
           close_err != MATIO_E_FILESYSTEM_ERROR_ON_CLOSE;
}

static int
test_readvar(const char *inputfile, const char *var, const char *output)
{
    int err = 0;
    mat_t *mat;

    redirect_output(output);

    mat = Mat_Open(inputfile, MAT_ACC_RDONLY);
    if ( mat ) {
        matvar_t *matvar = Mat_VarRead(mat, var);
        if ( matvar == NULL ) {
            err = 1;
        } else {
            Mat_VarPrint(matvar, 1);
            Mat_VarFree(matvar);
        }
        Mat_Close(mat);
    } else {
        err = 1;
    }

    return err;
}

static int
test_readdata(const char *inputfile, const char *var)
{
    int err = 0;
    mat_t *mat = Mat_Open(inputfile, MAT_ACC_RDONLY);
    matvar_t *matvar;

    if ( NULL == mat )
        return 1;
    matvar = Mat_VarReadInfo(mat, var);
#if defined(MAT73) && MAT73
    /* Reading the info leaves only the variable itself open */
    if ( NULL != matvar && MAT_FT_MAT73 == Mat_GetVersion(mat) &&
         1 != H5Fget_obj_count(*(hid_t *)mat->fp, H5F_OBJ_DATASET | H5F_OBJ_GROUP | H5F_OBJ_LOCAL) )
        err = 1;
#endif
    if ( NULL == matvar || Mat_VarReadDataAll(mat, matvar) ) {
        err = 1;
    } else {
#if defined(MAT73) && MAT73
        /* Once the data is read, only the variable itself keeps an HDF5 object open */
        if ( MAT_FT_MAT73 == Mat_GetVersion(mat) ) {
            ssize_t nobj = H5Fget_obj_count(*(hid_t *)mat->fp,
                                            H5F_OBJ_DATASET | H5F_OBJ_GROUP | H5F_OBJ_LOCAL);
            if ( 1 != nobj )
                err = 1;
        }
#endif
        if ( (MAT_C_STRUCT == matvar->class_type || MAT_C_CELL == matvar->class_type) &&
             NULL != matvar->data && matvar->data_size > 0 ) {
            matvar_t **elems = (matvar_t **)matvar->data;
            size_t i, n = matvar->nbytes / matvar->data_size;
            /* Read the first value of each element again, alternating both functions */
            for ( i = 0; i < n; i++ ) {
                matvar_t *e = elems[i];
                int start[2] = {0, 0}, stride[2] = {1, 1}, edge[2] = {1, 1};
                double buf;
                if ( NULL == e || e->class_type < MAT_C_DOUBLE || e->class_type > MAT_C_UINT64 ||
                     e->isComplex || 0 == e->nbytes || e->data_size <= 0 ||
                     (size_t)e->data_size > sizeof(buf) )
                    continue;
                if ( (i % 2 && 2 == e->rank ? Mat_VarReadData(mat, e, &buf, start, stride, edge)
                                            : Mat_VarReadDataLinear(mat, e, &buf, 0, 1, 1)) ||
                     memcmp(&buf, e->data, e->data_size) )
                    err = 1;
            }
        }
    }
    Mat_VarFree(matvar);
    Mat_Close(mat);
    return err;
}

static int
test_write_empty_struct(const char *output_name)
{
    int err = 0;
    mat_t *mat;
    matvar_t *matvar[5];

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        size_t dims[2] = {0, 1};
        matvar_t *struct_matvar;
        /* Write an empty structure with no fields */
        matvar[0] = NULL;
        struct_matvar = Mat_VarCreate("var1", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);

        /* Write empty structure with 2 fields */
        matvar[0] = Mat_VarCreate("field1", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[1] = Mat_VarCreate("field2", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[2] = NULL;
        dims[0] = 0;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("var2", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);

        /* Write scalar structure with empty fields */
        matvar[0] = Mat_VarCreate("field1", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[1] = Mat_VarCreate("field2", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[2] = NULL;
        dims[0] = 1;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("var3", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);

        /* Write scalar structure with empty fields */
        dims[0] = 0;
        dims[1] = 1;
        matvar[0] = Mat_VarCreate("field1", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[1] = Mat_VarCreate("field2", MAT_C_CHAR, MAT_T_UINT8, 2, dims, NULL, 0);
        matvar[2] = Mat_VarCreate("field1", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, NULL, 0);
        matvar[3] = Mat_VarCreate("field2", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);
        matvar[4] = NULL;
        dims[0] = 2;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("var4", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);

        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_after_failure(const char *output_name)
{
    size_t dims[2] = {1, 1};
    size_t huge_dims[2] = {1, 536870907};
    double a = 1.0, b = 2.0;
    int err = 0;
    mat_t *mat;
    matvar_t *matvar;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( NULL == mat )
        return 1;

    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, &a, 0);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);

    /* This write must fail: a cell array with unset elements cannot be written */
    dims[1] = 2;
    matvar = Mat_VarCreate("c", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);
    if ( MATIO_E_NO_ERROR == Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);

    /* This write must fail: the data fit in 32 bits, the whole element with its tags does not */
    matvar =
        Mat_VarCreate("huge", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, huge_dims, &a, MAT_F_DONT_COPY_DATA);
    if ( MATIO_E_NO_ERROR == Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);

    /* Variables written after the failed ones stay readable */
    dims[1] = 1;
    matvar = Mat_VarCreate("b", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, &b, 0);
    if ( Mat_VarWrite(mat, matvar, compression) )
        err++;
    Mat_VarFree(matvar);

    Mat_Close(mat);
    return err;
}

static int
test_write_struct_2d_logical(const char *output_name)
{
    size_t dims[2] = {5, 10};
    int err = 0, i, j;
    mat_uint32_t odd[50];
    mat_uint16_t even[50];
    mat_uint8_t lower_tri[25] = {
        0,
    };
    mat_t *mat;
    matvar_t *matvar[5], *struct_matvar;

    for ( i = 0; i < 50; i++ ) {
        odd[i] = i % 2;
        even[i] = !odd[i];
    }

    for ( i = 0; i < 5; i++ )
        for ( j = i; j < 5; j++ )
            lower_tri[j + 5 * i] = 1;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    matvar[0] = Mat_VarCreate("field1", MAT_C_UINT32, MAT_T_UINT32, 2, dims, odd,
                              MAT_F_DONT_COPY_DATA | MAT_F_LOGICAL);
    matvar[1] = Mat_VarCreate("field2", MAT_C_UINT16, MAT_T_UINT16, 2, dims, even,
                              MAT_F_DONT_COPY_DATA | MAT_F_LOGICAL);
    dims[0] = 0;
    dims[1] = 5;
    matvar[2] = Mat_VarCreate("field1", MAT_C_UINT8, MAT_T_UINT8, 2, dims, NULL,
                              MAT_F_DONT_COPY_DATA | MAT_F_LOGICAL);
    dims[0] = 5;
    dims[1] = 5;
    matvar[3] = Mat_VarCreate("field2", MAT_C_UINT8, MAT_T_UINT8, 2, dims, lower_tri,
                              MAT_F_DONT_COPY_DATA | MAT_F_LOGICAL);
    matvar[4] = NULL;
    dims[0] = 2;
    dims[1] = 1;
    struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
    Mat_VarWrite(mat, struct_matvar, compression);
    Mat_VarFree(struct_matvar);

    Mat_Close(mat);

    return err;
}

static int
test_write_struct_char(const char *output_name)
{
    int err = 0;
    mat_t *mat;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        const char *str =
            "aA1[bB2{cC3]dD4}eE5\\fF6|gG7;hH8:iI9'jJ0\"kK!,lL@<"
            "mM#.nN$>oO%/pP^?qQ& rR* sS( tT) uU- vV_ wW= xX+ yY` zZ~ ";
        const char *fieldnames[3] = {"field1", "field2", NULL};
        size_t dims[2];
        matvar_t *matvar, *struct_matvar;

        dims[0] = 2;
        dims[1] = 1;
        struct_matvar = Mat_VarCreateStruct2("a", 2, dims, fieldnames);
        dims[0] = 4;
        dims[1] = 26;
        matvar = Mat_VarCreate(fieldnames[1], MAT_C_CHAR, MAT_T_UTF8, 2, dims, (void *)str, 0);
        Mat_VarSetStructFieldByName(struct_matvar, fieldnames[1], 1, matvar);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_struct_2d_numeric(enum matio_classes matvar_class, const char *output_name,
                             int dim_append)
{
    size_t dims[2] = {3, 4};
    int err = 0, i;
    double d[50];
    float f[50];
    mat_int32_t i32[50];
    mat_uint32_t ui32[50];
    mat_int16_t i16[50];
    mat_uint16_t ui16[50];
    mat_int8_t i8[50];
    mat_uint8_t ui8[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64[50];
#endif
    void *data[4];
    mat_t *mat;
    matvar_t *matvar[5], *struct_matvar = NULL;
    enum matio_types data_type;

    for ( i = 0; i < 50; i++ ) {
        d[i] = i + 1;
        f[i] = (float)(i + 1);
        i32[i] = i + 1;
        ui32[i] = i + 1;
        i16[i] = i + 1;
        ui16[i] = i + 1;
        i8[i] = i + 1;
        ui8[i] = i + 1;
#ifdef HAVE_MAT_INT64_T
        i64[i] = i + 1;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64[i] = i + 1;
#endif
    }

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            data[0] = d;
            data[1] = d + 12;
            data[2] = d + 24;
            data[3] = d + 36;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            data[0] = f;
            data[1] = f + 12;
            data[2] = f + 24;
            data[3] = f + 36;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            data[0] = i64;
            data[1] = i64 + 12;
            data[2] = i64 + 24;
            data[3] = i64 + 36;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            data[0] = ui64;
            data[1] = ui64 + 12;
            data[2] = ui64 + 24;
            data[3] = ui64 + 36;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            data[0] = i32;
            data[1] = i32 + 12;
            data[2] = i32 + 24;
            data[3] = i32 + 36;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            data[0] = ui32;
            data[1] = ui32 + 12;
            data[2] = ui32 + 24;
            data[3] = ui32 + 36;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            data[0] = i16;
            data[1] = i16 + 12;
            data[2] = i16 + 24;
            data[3] = i16 + 36;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            data[0] = ui16;
            data[1] = ui16 + 12;
            data[2] = ui16 + 24;
            data[3] = ui16 + 36;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            data[0] = i8;
            data[1] = i8 + 12;
            data[2] = i8 + 24;
            data[3] = i8 + 36;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            data[0] = ui8;
            data[1] = ui8 + 12;
            data[2] = ui8 + 24;
            data[3] = ui8 + 36;
            data_type = MAT_T_UINT8;
            break;
        default:
            return 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    matvar[0] =
        Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data[0], MAT_F_DONT_COPY_DATA);
    matvar[1] =
        Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data[1], MAT_F_DONT_COPY_DATA);
    if ( 0 == dim_append ) {
        matvar[2] = Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data[2],
                                  MAT_F_DONT_COPY_DATA);
        matvar[3] = Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data[3],
                                  MAT_F_DONT_COPY_DATA);
        matvar[4] = NULL;
        dims[0] = 2;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err = Mat_VarWrite(mat, struct_matvar, compression);
    } else if ( 1 == dim_append ) {
        matvar[2] = NULL;
        dims[0] = 1;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err = Mat_VarWriteAppend(mat, struct_matvar, compression, dim_append);
        Mat_VarFree(struct_matvar);
        dims[0] = 3;
        dims[1] = 4;
        matvar[0] = Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data[2],
                                  MAT_F_DONT_COPY_DATA);
        matvar[1] = Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data[3],
                                  MAT_F_DONT_COPY_DATA);
        dims[0] = 1;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err += Mat_VarWriteAppend(mat, struct_matvar, compression, dim_append);
    }
    Mat_VarFree(struct_matvar);

    Mat_Close(mat);

    return err;
}

static int
test_write_struct_complex_2d_numeric(enum matio_classes matvar_class, const char *output_name,
                                     int dim_append)
{
    size_t dims[2] = {3, 4};
    int err = 0, i;
    double d_real[50], d_imag[50];
    float f_real[50], f_imag[50];
    mat_int32_t i32_real[50], i32_imag[50];
    mat_uint32_t ui32_real[50], ui32_imag[50];
    mat_int16_t i16_real[50], i16_imag[50];
    mat_uint16_t ui16_real[50], ui16_imag[50];
    mat_int8_t i8_real[50], i8_imag[50];
    mat_uint8_t ui8_real[50], ui8_imag[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64_real[50], i64_imag[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64_real[50], ui64_imag[50];
#endif
    mat_complex_split_t data[4];
    mat_t *mat;
    matvar_t *matvar[5], *struct_matvar = NULL;
    enum matio_types data_type;

    for ( i = 0; i < 50; i++ ) {
        d_real[i] = i + 1;
        d_imag[i] = i + 51;
        f_real[i] = (float)(i + 1);
        f_imag[i] = (float)(i + 51);
        i32_real[i] = i + 1;
        i32_imag[i] = i + 51;
        ui32_real[i] = i + 1;
        ui32_imag[i] = i + 51;
        i16_real[i] = i + 1;
        i16_imag[i] = i + 51;
        ui16_real[i] = i + 1;
        ui16_imag[i] = i + 51;
        i8_real[i] = i + 1;
        i8_imag[i] = i + 51;
        ui8_real[i] = i + 1;
        ui8_imag[i] = i + 51;
#ifdef HAVE_MAT_INT64_T
        i64_real[i] = i + 1;
        i64_imag[i] = i + 51;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64_real[i] = i + 1;
        ui64_imag[i] = i + 51;
#endif
    }

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            data[0].Re = d_real;
            data[0].Im = d_imag;
            data[1].Re = d_real + 12;
            data[1].Im = d_imag + 12;
            data[2].Re = d_real + 24;
            data[2].Im = d_imag + 24;
            data[3].Re = d_real + 36;
            data[3].Im = d_imag + 36;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            data[0].Re = f_real;
            data[0].Im = f_imag;
            data[1].Re = f_real + 12;
            data[1].Im = f_imag + 12;
            data[2].Re = f_real + 24;
            data[2].Im = f_imag + 24;
            data[3].Re = f_real + 36;
            data[3].Im = f_imag + 36;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            data[0].Re = i64_real;
            data[0].Im = i64_imag;
            data[1].Re = i64_real + 12;
            data[1].Im = i64_imag + 12;
            data[2].Re = i64_real + 24;
            data[2].Im = i64_imag + 24;
            data[3].Re = i64_real + 36;
            data[3].Im = i64_imag + 36;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            data[0].Re = ui64_real;
            data[0].Im = ui64_imag;
            data[1].Re = ui64_real + 12;
            data[1].Im = ui64_imag + 12;
            data[2].Re = ui64_real + 24;
            data[2].Im = ui64_imag + 24;
            data[3].Re = ui64_real + 36;
            data[3].Im = ui64_imag + 36;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            data[0].Re = i32_real;
            data[0].Im = i32_imag;
            data[1].Re = i32_real + 12;
            data[1].Im = i32_imag + 12;
            data[2].Re = i32_real + 24;
            data[2].Im = i32_imag + 24;
            data[3].Re = i32_real + 36;
            data[3].Im = i32_imag + 36;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            data[0].Re = ui32_real;
            data[0].Im = ui32_imag;
            data[1].Re = ui32_real + 12;
            data[1].Im = ui32_imag + 12;
            data[2].Re = ui32_real + 24;
            data[2].Im = ui32_imag + 24;
            data[3].Re = ui32_real + 36;
            data[3].Im = ui32_imag + 36;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            data[0].Re = i16_real;
            data[0].Im = i16_imag;
            data[1].Re = i16_real + 12;
            data[1].Im = i16_imag + 12;
            data[2].Re = i16_real + 24;
            data[2].Im = i16_imag + 24;
            data[3].Re = i16_real + 36;
            data[3].Im = i16_imag + 36;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            data[0].Re = ui16_real;
            data[0].Im = ui16_imag;
            data[1].Re = ui16_real + 12;
            data[1].Im = ui16_imag + 12;
            data[2].Re = ui16_real + 24;
            data[2].Im = ui16_imag + 24;
            data[3].Re = ui16_real + 36;
            data[3].Im = ui16_imag + 36;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            data[0].Re = i8_real;
            data[0].Im = i8_imag;
            data[1].Re = i8_real + 12;
            data[1].Im = i8_imag + 12;
            data[2].Re = i8_real + 24;
            data[2].Im = i8_imag + 24;
            data[3].Re = i8_real + 36;
            data[3].Im = i8_imag + 36;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            data[0].Re = ui8_real;
            data[0].Im = ui8_imag;
            data[1].Re = ui8_real + 12;
            data[1].Im = ui8_imag + 12;
            data[2].Re = ui8_real + 24;
            data[2].Im = ui8_imag + 24;
            data[3].Re = ui8_real + 36;
            data[3].Im = ui8_imag + 36;
            data_type = MAT_T_UINT8;
            break;
        default:
            return 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    matvar[0] = Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    matvar[1] = Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data + 1,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    if ( 0 == dim_append ) {
        matvar[2] = Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data + 2,
                                  MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
        matvar[3] = Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data + 3,
                                  MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
        matvar[4] = NULL;
        dims[0] = 2;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err = Mat_VarWrite(mat, struct_matvar, compression);
    } else if ( 1 == dim_append ) {
        matvar[2] = NULL;
        dims[0] = 1;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err = Mat_VarWriteAppend(mat, struct_matvar, compression, dim_append);
        Mat_VarFree(struct_matvar);
        dims[0] = 3;
        dims[1] = 4;
        matvar[0] = Mat_VarCreate("field1", matvar_class, data_type, 2, dims, data + 2,
                                  MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
        matvar[1] = Mat_VarCreate("field2", matvar_class, data_type, 2, dims, data + 3,
                                  MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
        dims[0] = 1;
        dims[1] = 1;
        struct_matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, matvar, 0);
        err += Mat_VarWriteAppend(mat, struct_matvar, compression, dim_append);
    }
    Mat_VarFree(struct_matvar);

    Mat_Close(mat);

    return err;
}

static int
test_write_empty_cell(const char *output_name)
{
    int err = 0;
    mat_t *mat;
    matvar_t *matvar[5];

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        size_t dims[2] = {0, 1};
        matvar_t *cell_matvar;
        /* Write an empty cell */
        cell_matvar = Mat_VarCreate("var1", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);
        Mat_VarWrite(mat, cell_matvar, compression);
        Mat_VarFree(cell_matvar);

        /* Write cell with empty element */
        matvar[0] = Mat_VarCreate("field1", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[1] = Mat_VarCreate("field2", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
        matvar[2] = NULL;
        dims[0] = 2;
        dims[1] = 1;
        cell_matvar = Mat_VarCreate("var2", MAT_C_CELL, MAT_T_CELL, 2, dims, matvar, 0);
        Mat_VarWrite(mat, cell_matvar, compression);
        Mat_VarFree(cell_matvar);

        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_cell_empty_struct(const char *output_name)
{
    int err = 0;
    mat_t *mat;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat ) {
        size_t dims[2] = {1, 3};
        int i;
        const double data[4] = {51., 53., 52., 54.};
        const char *fieldnames[4] = {"field1", "field2", "field3", NULL};
        matvar_t *cell_matvar = Mat_VarCreate("var1", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);

        for ( i = 0; i < 3; ++i ) {
            matvar_t *matvar, *struct_matvar;
            dims[0] = 1;
            dims[1] = 1;
            struct_matvar = Mat_VarCreateStruct2("s", 2, dims, fieldnames);

            dims[0] = 2;
            dims[1] = 2;
            matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data, 0);
            Mat_VarSetStructFieldByName(struct_matvar, "field1", 0, matvar);
            /* Do not set field2 and field3 by purpose */

            Mat_VarSetCell(cell_matvar, i, struct_matvar);
        }
        Mat_VarWrite(mat, cell_matvar, compression);
        Mat_VarFree(cell_matvar);

        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_cell_2d_logical(const char *output_name)
{
    size_t dims[2] = {5, 5};
    int err = 0, i, j;
    mat_uint32_t upper_tri[25] = {
        0,
    };
    mat_uint16_t lower_tri[25] = {
        0,
    };
    mat_uint8_t eye[25] = {
        0,
    };
    mat_t *mat;
    matvar_t *matvar[5] =
        {
            NULL,
        },
             *cell_matvar;

    for ( i = 0; i < 5; i++ ) {
        eye[5 * i + i] = 1;
        for ( j = 0; j <= i; j++ )
            upper_tri[j + 5 * i] = 1;
        for ( j = i; j < 5; j++ )
            lower_tri[j + 5 * i] = 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    matvar[0] = Mat_VarCreate(NULL, MAT_C_UINT32, MAT_T_UINT32, 2, dims, upper_tri, MAT_F_LOGICAL);
    matvar[1] = Mat_VarCreate(NULL, MAT_C_UINT16, MAT_T_UINT16, 2, dims, lower_tri, MAT_F_LOGICAL);
    matvar[2] = Mat_VarCreate(NULL, MAT_C_UINT8, MAT_T_UINT8, 2, dims, eye, MAT_F_LOGICAL);
    dims[0] = 0;
    matvar[3] = Mat_VarCreate(NULL, MAT_C_UINT8, MAT_T_UINT8, 2, dims, NULL, MAT_F_LOGICAL);

    dims[0] = 4;
    dims[1] = 1;
    cell_matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, dims, matvar, 0);
    Mat_VarWrite(mat, cell_matvar, compression);
    Mat_VarFree(cell_matvar);
    Mat_Close(mat);

    return err;
}

static int
test_write_cell_2d_numeric(enum matio_classes matvar_class, const char *output_name)
{
    size_t dims[2] = {5, 10};
    int err = 0, i;
    double d[50];
    float f[50];
    mat_int32_t i32[50];
    mat_uint32_t ui32[50];
    mat_int16_t i16[50];
    mat_uint16_t ui16[50];
    mat_int8_t i8[50];
    mat_uint8_t ui8[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64[50];
#endif
    void *data[4] = {NULL, NULL, NULL, NULL};
    mat_t *mat;
    matvar_t *matvar[5], *cell_matvar;
    enum matio_types data_type;

    for ( i = 0; i < 50; i++ ) {
        d[i] = i + 1;
        f[i] = (float)(i + 1);
        i32[i] = i + 1;
        ui32[i] = i + 1;
        i16[i] = i + 1;
        ui16[i] = i + 1;
        i8[i] = i + 1;
        ui8[i] = i + 1;
#ifdef HAVE_MAT_INT64_T
        i64[i] = i + 1;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64[i] = i + 1;
#endif
    }

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            data[0] = d;
            data[1] = d + 12;
            data[2] = d + 24;
            data[3] = d + 36;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            data[0] = f;
            data[1] = f + 12;
            data[2] = f + 24;
            data[3] = f + 36;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            data[0] = i64;
            data[1] = i64 + 12;
            data[2] = i64 + 24;
            data[3] = i64 + 36;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            data[0] = ui64;
            data[1] = ui64 + 12;
            data[2] = ui64 + 24;
            data[3] = ui64 + 36;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            data[0] = i32;
            data[1] = i32 + 12;
            data[2] = i32 + 24;
            data[3] = i32 + 36;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            data[0] = ui32;
            data[1] = ui32 + 12;
            data[2] = ui32 + 24;
            data[3] = ui32 + 36;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            data[0] = i16;
            data[1] = i16 + 12;
            data[2] = i16 + 24;
            data[3] = i16 + 36;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            data[0] = ui16;
            data[1] = ui16 + 12;
            data[2] = ui16 + 24;
            data[3] = ui16 + 36;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            data[0] = i8;
            data[1] = i8 + 12;
            data[2] = i8 + 24;
            data[3] = i8 + 36;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            data[0] = ui8;
            data[1] = ui8 + 12;
            data[2] = ui8 + 24;
            data[3] = ui8 + 36;
            data_type = MAT_T_UINT8;
            break;
        default:
            return 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    dims[0] = 3;
    dims[1] = 4;
    matvar[0] =
        Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data[0], MAT_F_DONT_COPY_DATA);
    matvar[1] =
        Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data[1], MAT_F_DONT_COPY_DATA);
    matvar[2] =
        Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data[2], MAT_F_DONT_COPY_DATA);
    matvar[3] =
        Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data[3], MAT_F_DONT_COPY_DATA);
    matvar[4] = NULL;
    dims[0] = 4;
    dims[1] = 1;
    cell_matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, dims, matvar, 0);
    Mat_VarWrite(mat, cell_matvar, compression);
    Mat_VarFree(cell_matvar);

    Mat_Close(mat);

    return err;
}

static int
test_write_cell_complex_2d_numeric(enum matio_classes matvar_class, const char *output_name)
{
    size_t dims[2] = {5, 10};
    int err = 0, i;
    double d_real[50], d_imag[50];
    float f_real[50], f_imag[50];
    mat_int32_t i32_real[50], i32_imag[50];
    mat_uint32_t ui32_real[50], ui32_imag[50];
    mat_int16_t i16_real[50], i16_imag[50];
    mat_uint16_t ui16_real[50], ui16_imag[50];
    mat_int8_t i8_real[50], i8_imag[50];
    mat_uint8_t ui8_real[50], ui8_imag[50];
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64_real[50], i64_imag[50];
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64_real[50], ui64_imag[50];
#endif
    mat_complex_split_t data[4] = {
        {NULL, NULL},
    };
    mat_t *mat;
    matvar_t *matvar[5], *cell_matvar;
    enum matio_types data_type;

    for ( i = 0; i < 50; i++ ) {
        d_real[i] = i + 1;
        d_imag[i] = i + 51;
        f_real[i] = (float)(i + 1);
        f_imag[i] = (float)(i + 51);
        i32_real[i] = i + 1;
        i32_imag[i] = i + 51;
        ui32_real[i] = i + 1;
        ui32_imag[i] = i + 51;
        i16_real[i] = i + 1;
        i16_imag[i] = i + 51;
        ui16_real[i] = i + 1;
        ui16_imag[i] = i + 51;
        i8_real[i] = i + 1;
        i8_imag[i] = i + 51;
        ui8_real[i] = i + 1;
        ui8_imag[i] = i + 51;
#ifdef HAVE_MAT_INT64_T
        i64_real[i] = i + 1;
        i64_imag[i] = i + 51;
#endif
#ifdef HAVE_MAT_UINT64_T
        ui64_real[i] = i + 1;
        ui64_imag[i] = i + 51;
#endif
    }

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            data[0].Re = d_real;
            data[0].Im = d_imag;
            data[1].Re = d_real + 12;
            data[1].Im = d_imag + 12;
            data[2].Re = d_real + 24;
            data[2].Im = d_imag + 24;
            data[3].Re = d_real + 36;
            data[3].Im = d_imag + 36;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            data[0].Re = f_real;
            data[0].Im = f_imag;
            data[1].Re = f_real + 12;
            data[1].Im = f_imag + 12;
            data[2].Re = f_real + 24;
            data[2].Im = f_imag + 24;
            data[3].Re = f_real + 36;
            data[3].Im = f_imag + 36;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            data[0].Re = i64_real;
            data[0].Im = i64_imag;
            data[1].Re = i64_real + 12;
            data[1].Im = i64_imag + 12;
            data[2].Re = i64_real + 24;
            data[2].Im = i64_imag + 24;
            data[3].Re = i64_real + 36;
            data[3].Im = i64_imag + 36;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            data[0].Re = ui64_real;
            data[0].Im = ui64_imag;
            data[1].Re = ui64_real + 12;
            data[1].Im = ui64_imag + 12;
            data[2].Re = ui64_real + 24;
            data[2].Im = ui64_imag + 24;
            data[3].Re = ui64_real + 36;
            data[3].Im = ui64_imag + 36;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            data[0].Re = i32_real;
            data[0].Im = i32_imag;
            data[1].Re = i32_real + 12;
            data[1].Im = i32_imag + 12;
            data[2].Re = i32_real + 24;
            data[2].Im = i32_imag + 24;
            data[3].Re = i32_real + 36;
            data[3].Im = i32_imag + 36;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            data[0].Re = ui32_real;
            data[0].Im = ui32_imag;
            data[1].Re = ui32_real + 12;
            data[1].Im = ui32_imag + 12;
            data[2].Re = ui32_real + 24;
            data[2].Im = ui32_imag + 24;
            data[3].Re = ui32_real + 36;
            data[3].Im = ui32_imag + 36;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            data[0].Re = i16_real;
            data[0].Im = i16_imag;
            data[1].Re = i16_real + 12;
            data[1].Im = i16_imag + 12;
            data[2].Re = i16_real + 24;
            data[2].Im = i16_imag + 24;
            data[3].Re = i16_real + 36;
            data[3].Im = i16_imag + 36;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            data[0].Re = ui16_real;
            data[0].Im = ui16_imag;
            data[1].Re = ui16_real + 12;
            data[1].Im = ui16_imag + 12;
            data[2].Re = ui16_real + 24;
            data[2].Im = ui16_imag + 24;
            data[3].Re = ui16_real + 36;
            data[3].Im = ui16_imag + 36;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            data[0].Re = i8_real;
            data[0].Im = i8_imag;
            data[1].Re = i8_real + 12;
            data[1].Im = i8_imag + 12;
            data[2].Re = i8_real + 24;
            data[2].Im = i8_imag + 24;
            data[3].Re = i8_real + 36;
            data[3].Im = i8_imag + 36;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            data[0].Re = ui8_real;
            data[0].Im = ui8_imag;
            data[1].Re = ui8_real + 12;
            data[1].Im = ui8_imag + 12;
            data[2].Re = ui8_real + 24;
            data[2].Im = ui8_imag + 24;
            data[3].Re = ui8_real + 36;
            data[3].Im = ui8_imag + 36;
            data_type = MAT_T_UINT8;
            break;
        default:
            return 1;
    }

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat ) {
        return 1;
    }

    dims[0] = 3;
    dims[1] = 4;
    matvar[0] = Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    matvar[1] = Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data + 1,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    matvar[2] = Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data + 2,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    matvar[3] = Mat_VarCreate(NULL, matvar_class, data_type, 2, dims, data + 3,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
    matvar[4] = NULL;
    dims[0] = 4;
    dims[1] = 1;
    cell_matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, dims, matvar, 0);
    Mat_VarWrite(mat, cell_matvar, compression);
    Mat_VarFree(cell_matvar);

    Mat_Close(mat);

    return err;
}

static int
test_write_null(const char *output_name)
{
    int err = 0;
    mat_t *mat;
    matvar_t *struct_fields[5] = {NULL, NULL, NULL, NULL, NULL};

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat != NULL ) {
        size_t dims[3] = {0, 1, 10};
        matvar_t *struct_matvar, *cell_matvar;
        struct_fields[0] = Mat_VarCreate("d_null", MAT_C_DOUBLE, MAT_T_DOUBLE, 3, dims, NULL, 0);
        Mat_VarWrite(mat, struct_fields[0], compression);
        struct_fields[1] =
            Mat_VarCreate("cd_null", MAT_C_DOUBLE, MAT_T_DOUBLE, 3, dims, NULL, MAT_F_COMPLEX);
        Mat_VarWrite(mat, struct_fields[1], compression);
        struct_fields[2] = Mat_VarCreate("char_null", MAT_C_CHAR, MAT_T_UINT8, 2, dims, NULL, 0);
        Mat_VarWrite(mat, struct_fields[2], compression);
        struct_matvar = Mat_VarCreate("struct_null", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, NULL, 0);
        Mat_VarWrite(mat, struct_matvar, compression);
        Mat_VarFree(struct_matvar);
        struct_matvar = Mat_VarCreate("struct_empty_with_fields", MAT_C_STRUCT, MAT_T_STRUCT, 3,
                                      dims, struct_fields, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, struct_matvar, compression);
        /* Reset data to NULL so the fields are not free'd */
        struct_matvar->data = NULL;
        Mat_VarFree(struct_matvar);
        dims[0] = 1;
        struct_matvar = Mat_VarCreate("struct_null_fields", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims,
                                      struct_fields, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, struct_matvar, compression);
        /* Reset data to NULL so the fields are not free'd */
        struct_matvar->data = NULL;
        Mat_VarFree(struct_matvar);
        dims[0] = 0;
        cell_matvar =
            Mat_VarCreate("cell_null", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, cell_matvar, compression);
        Mat_VarFree(cell_matvar);

        dims[0] = 3;
        cell_matvar = Mat_VarCreate("cell_null_cells", MAT_C_CELL, MAT_T_CELL, 2, dims,
                                    struct_fields, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, cell_matvar, compression);
        /* Reset data to NULL so the cells are not free'd */
        cell_matvar->data = NULL;
        Mat_VarFree(cell_matvar);

        Mat_VarFree(struct_fields[0]);
        Mat_VarFree(struct_fields[1]);
        Mat_VarFree(struct_fields[2]);
        Mat_Close(mat);
    } else {
        err = 1;
    }

    return err;
}

static int
test_struct_api_create(void)
{
    size_t dims[2] = {5, 10};
    int err = 0;
    matvar_t *matvar;
    const char *fieldnames[3] = {"field1", "field2", NULL};

    dims[0] = 2;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("a", 2, dims, fieldnames);
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    matvar = Mat_VarCreateStruct2("b", 2, dims, NULL);
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    dims[0] = 0;
    dims[1] = 0;
    matvar = Mat_VarCreateStruct2("c", 2, dims, fieldnames);
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    matvar = Mat_VarCreateStruct2("d", 2, dims, fieldnames);
    free(matvar->internal->fieldnames[0]);
    free(matvar->internal->fieldnames[1]);
    free(matvar->internal->fieldnames);
    matvar->internal->fieldnames = NULL;
    matvar->internal->num_fields = 2;
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    return err;
}

static int
test_struct_api_create_null_field(void)
{
    size_t dims[2] = {2, 1};
    int err = 0;
    matvar_t *matvar;
    const char *fieldnames[3] = {"field1", NULL, "field3"};

    /* A NULL fieldname must not lead to invalid frees: creation has to fail cleanly */
    matvar = Mat_VarCreateStruct("a", 2, dims, fieldnames, 3);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL struct for NULL fieldname\n");
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("NULL fieldname rejected\n");
    }

    /* The first fieldname is valid, so creation has to succeed */
    matvar = Mat_VarCreateStruct("b", 2, dims, fieldnames, 1);
    if ( NULL == matvar ) {
        printf("Unexpected NULL struct for valid fieldname\n");
        err = 1;
    } else {
        Mat_VarPrint(matvar, 1);
        Mat_VarFree(matvar);
    }

    return err;
}

static void
silent_logfunc(int log_level, const char *message)
{
    /* Discard expected diagnostic messages */
    (void)log_level;
    (void)message;
}

static int
test_var_api_create_overflow_dims(void)
{
    size_t dims[2];
    int err = 0;
    matvar_t *matvar;

    dims[0] = ~(size_t)0;
    dims[1] = ~(size_t)0;

    /* The number of elements must not wrap around silently */
    Mat_LogInitFunc("test_mat", silent_logfunc);
    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, 0);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL variable for overflowing dimensions\n");
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("Overflowing dimensions rejected\n");
    }

    matvar = Mat_VarCreateStruct("b", 2, dims, NULL, 0);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL struct for overflowing dimensions\n");
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("Overflowing struct dimensions rejected\n");
    }
    Mat_LogClose();

    return err;
}

static int
test_var_api_create_negative_rank(void)
{
    size_t dims[2] = {2, 3};
    int err = 0;
    matvar_t *matvar;

    /* A negative rank must be rejected */
    matvar = Mat_VarCreate("a", MAT_C_DOUBLE, MAT_T_DOUBLE, -1, dims, NULL, 0);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL variable for negative rank\n");
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("Negative rank rejected\n");
    }

    matvar = Mat_VarCreateStruct("b", -1, dims, NULL, 0);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL struct for negative rank\n");
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("Negative rank rejected for struct\n");
    }

    return err;
}

static int
test_var_api_create_null_fieldname(void)
{
    size_t dims[2] = {1, 1};
    int err = 0;
    matvar_t *field, *matvar;
    matvar_t *fields[2];

    field = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, NULL, MAT_F_DONT_COPY_DATA);
    if ( NULL == field ) {
        printf("Unexpected NULL field\n");
        return 1;
    }
    fields[0] = field;
    fields[1] = NULL;

    /* A NULL fieldname must not lead to invalid reads: creation has to fail cleanly */
    matvar = Mat_VarCreate("a", MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, fields, MAT_F_DONT_COPY_DATA);
    if ( NULL != matvar ) {
        printf("Unexpected non-NULL struct for NULL fieldname\n");
        matvar->data = NULL;
        Mat_VarFree(matvar);
        err = 1;
    } else {
        printf("NULL fieldname rejected\n");
    }
    Mat_VarFree(field);

    return err;
}

static int
test_struct_api_setfield(void)
{
    size_t dims[2];
    int err = 0;
    const double data1[2] = {0, 1}, data2[3] = {2, 3, 4}, data3[3] = {5, 6, 7}, data4[2] = {8, 9};
    matvar_t *fields[5], *matvar;
    const char *fieldnames[3] = {"field1", "field2", NULL};

    dims[0] = 2;
    dims[1] = 1;
    fields[0] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data1, MAT_F_DONT_COPY_DATA);
    dims[0] = 3;
    dims[1] = 1;
    fields[1] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data2, MAT_F_DONT_COPY_DATA);
    dims[0] = 1;
    dims[1] = 3;
    fields[2] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data3, MAT_F_DONT_COPY_DATA);
    dims[0] = 1;
    dims[1] = 2;
    fields[3] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data4, MAT_F_DONT_COPY_DATA);
    dims[0] = 2;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("a", 2, dims, fieldnames);
    Mat_VarSetStructFieldByName(matvar, "field1", 0, fields[0]);
    Mat_VarSetStructFieldByName(matvar, "field2", 0, fields[1]);
    Mat_VarSetStructFieldByName(matvar, "field1", 1, fields[2]);
    Mat_VarSetStructFieldByName(matvar, "field2", 1, fields[3]);
    Mat_VarPrint(matvar, 1);
    /* Set data to NULL so the fields are not free'd */
    matvar->data = NULL;
    Mat_VarFree(matvar);

    dims[0] = 2;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("b", 2, dims, fieldnames);
    Mat_VarSetStructFieldByIndex(matvar, 0, 0, fields[3]);
    Mat_VarSetStructFieldByIndex(matvar, 1, 0, fields[2]);
    Mat_VarSetStructFieldByIndex(matvar, 0, 1, fields[1]);
    Mat_VarSetStructFieldByIndex(matvar, 1, 1, fields[0]);
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    dims[0] = 1;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("c", 2, dims, fieldnames);
    if ( matvar == NULL ) {
        return 1;
    }
    fields[0] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data1, MAT_F_DONT_COPY_DATA);
    fields[1] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data2, MAT_F_DONT_COPY_DATA);
    Mat_VarSetStructFieldByName(matvar, "field1", 0, fields[0]);
    Mat_VarSetStructFieldByIndex(matvar, 1, 0, fields[1]);

    if ( Mat_VarSetStructFieldByName(matvar, NULL, 0, fields[0]) != NULL ) {
        err = 1;
    }
    if ( Mat_VarSetStructFieldByName(matvar, "field1", 0, NULL) != fields[0] ||
         Mat_VarGetStructFieldByName(matvar, "field1", 0) != NULL ) {
        err = 1;
    }
    if ( Mat_VarSetStructFieldByIndex(matvar, 1, 0, NULL) != fields[1] ||
         Mat_VarGetStructFieldByIndex(matvar, 1, 0) != NULL ) {
        err = 1;
    }
    Mat_VarFree(fields[0]);
    Mat_VarFree(fields[1]);
    Mat_VarFree(matvar);

    return err;
}

static int
test_struct_api_getfieldnames(void)
{
    size_t dims[2];
    int err = 0;
    matvar_t *matvar;
    const char *fieldnames[5] = {"field1", "field2", "field3", "field4", NULL};
    unsigned nfields, i;
    char *const *fieldnames2;

    dims[0] = 2;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("a", 2, dims, fieldnames);
    nfields = Mat_VarGetNumberOfFields(matvar);
    fieldnames2 = Mat_VarGetStructFieldnames(matvar);
    printf("Fieldnames of \"a\":\n");
    if ( nfields < 1 ) {
        printf("  None\n");
    } else {
        for ( i = 0; i < nfields; i++ )
            printf("  %3u. %s\n", i, fieldnames2[i]);
    }
    Mat_VarFree(matvar);

    matvar = Mat_VarCreateStruct2("b", 2, dims, NULL);
    nfields = Mat_VarGetNumberOfFields(matvar);
    fieldnames2 = Mat_VarGetStructFieldnames(matvar);
    printf("Fieldnames of \"b\":\n");
    if ( nfields < 1 ) {
        printf("  None\n");
    } else {
        for ( i = 0; i < nfields; i++ )
            printf("  %3u. %s\n", i, fieldnames2[i]);
    }
    Mat_VarFree(matvar);

    nfields = Mat_VarGetNumberOfFields(NULL);
    fieldnames2 = Mat_VarGetStructFieldnames(NULL);
    printf("Fieldnames of \"NULL\":\n");
    if ( nfields < 1 ) {
        printf("  None\n");
    } else {
        for ( i = 0; i < nfields; i++ )
            printf("  %3u. %s\n", i, fieldnames2[i]);
    }

    return err;
}

static int
test_struct_api_addfield(void)
{
    size_t dims[2];
    const double data1[2] = {0, 1}, data2[3] = {2, 3, 4}, data3[3] = {5, 6, 7}, data4[2] = {8, 9};
    matvar_t *fields[5], *matvar;

    dims[0] = 2;
    dims[1] = 1;
    matvar = Mat_VarCreateStruct2("a", 2, dims, NULL);

    dims[0] = 2;
    dims[1] = 1;
    fields[0] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data1, MAT_F_DONT_COPY_DATA);
    dims[0] = 3;
    dims[1] = 1;
    fields[1] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data2, MAT_F_DONT_COPY_DATA);
    dims[0] = 1;
    dims[1] = 3;
    fields[2] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data3, MAT_F_DONT_COPY_DATA);
    dims[0] = 1;
    dims[1] = 2;
    fields[3] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data4, MAT_F_DONT_COPY_DATA);
    Mat_VarAddStructField(matvar, "field1");
    Mat_VarSetStructFieldByName(matvar, "field1", 0, fields[0]);
    Mat_VarSetStructFieldByName(matvar, "field1", 1, fields[2]);
    Mat_VarAddStructField(matvar, "field2");
    Mat_VarSetStructFieldByName(matvar, "field2", 0, fields[1]);
    Mat_VarSetStructFieldByName(matvar, "field2", 1, fields[3]);
    Mat_VarPrint(matvar, 1);

    Mat_VarFree(matvar);

    return 0;
}

static int
test_struct_api_getlinear(void)
{
    size_t dims[2];
    int err = 0, i;
    double r[12] = {0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11},
           c[12] = {12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23};
    mat_complex_split_t z[12];
    matvar_t *matvar, *matvar2;
    const char *fieldnames[4] = {"r", "c", "z", NULL};

    dims[0] = 3;
    dims[1] = 4;
    matvar = Mat_VarCreateStruct2("a", 2, dims, fieldnames);

    dims[0] = 1;
    dims[1] = 1;

    for ( i = 0; i < 12; i++ ) {
        matvar_t *field =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, r + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetStructFieldByName(matvar, "r", i, field);
        field =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, c + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetStructFieldByName(matvar, "c", i, field);
        z[i].Re = r + i;
        z[i].Im = c + i;
        field = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, z + i,
                              MAT_F_DONT_COPY_DATA | MAT_F_COMPLEX);
        Mat_VarSetStructFieldByName(matvar, "z", i, field);
    }

    /* Read the second row of data */
    matvar2 = Mat_VarGetStructsLinear(matvar, 1, 3, 4, 0);
    Mat_VarPrint(matvar2, 1);
    Mat_VarFree(matvar2);

    /* Read the first column of data */
    matvar2 = Mat_VarGetStructsLinear(matvar, 0, 1, 3, 0);
    Mat_VarPrint(matvar2, 1);
    Mat_VarFree(matvar2);

    /* Read diagonal */
    matvar2 = Mat_VarGetStructsLinear(matvar, 0, 4, 3, 0);
    Mat_VarPrint(matvar2, 1);
    Mat_VarFree(matvar2);

    Mat_VarFree(matvar);

    /* Linearly index a rank 3 structure: the result is a column vector */
    {
        size_t dims3[3] = {2, 2, 3};
        const char *fieldnames3[2] = {"r", NULL};
        matvar = Mat_VarCreateStruct2("b", 3, dims3, fieldnames3);
        for ( i = 0; i < 12; i++ ) {
            matvar_t *field = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, r + i,
                                            MAT_F_DONT_COPY_DATA);
            Mat_VarSetStructFieldByName(matvar, "r", i, field);
        }
        matvar2 = Mat_VarGetStructsLinear(matvar, 2, 5, 2, 0);
        Mat_VarPrint(matvar2, 1);
        Mat_VarFree(matvar2);
        Mat_VarFree(matvar);
    }

    return err;
}

static int
test_struct_api_get(void)
{
    size_t dims[4];
    int err = 0, i, start[4], stride[4], edge[4];
    double r[360] =
        {
            0,
        },
           c[360] = {
               0,
           };
    matvar_t *matvar, *matvar2;
    const char *fieldnames[3] = {"r", "c", NULL};

    dims[0] = 3;
    dims[1] = 4;
    dims[2] = 5;
    dims[3] = 6;
    matvar = Mat_VarCreateStruct2("a", 4, dims, fieldnames);

    dims[0] = 1;
    dims[1] = 1;

    for ( i = 0; i < 360; i++ ) {
        matvar_t *field;
        r[i] = i + 1;
        c[i] = -(i + 1);
        field =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, r + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetStructFieldByName(matvar, "r", i, field);
        field =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, c + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetStructFieldByName(matvar, "c", i, field);
    }

    /* Read a(2,2:3,1:2:5,2:4:end) - MATLAB 1-relative indices */
    start[0] = 1;
    start[1] = 1;
    start[2] = 0;
    start[3] = 1;
    stride[0] = 0;
    stride[1] = 1;
    stride[2] = 2;
    stride[3] = 4;
    edge[0] = 1;
    edge[1] = 2;
    edge[2] = 3;
    edge[3] = 2;
    matvar2 = Mat_VarGetStructs(matvar, start, stride, edge, 0);
    Mat_VarPrint(matvar2, 1);
    Mat_VarFree(matvar2);

    Mat_VarFree(matvar);

    /* Index a rank 1 structure with 1-element start/stride/edge arrays */
    {
        size_t dims1[1] = {4};
        int start1[1] = {1}, stride1[1] = {2}, edge1[1] = {2};
        const char *fieldnames1[2] = {"r", NULL};
        matvar = Mat_VarCreateStruct2("b", 1, dims1, fieldnames1);
        for ( i = 0; i < 4; i++ ) {
            matvar_t *field = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, r + i,
                                            MAT_F_DONT_COPY_DATA);
            Mat_VarSetStructFieldByName(matvar, "r", i, field);
        }
        matvar2 = Mat_VarGetStructs(matvar, start1, stride1, edge1, 0);
        Mat_VarPrint(matvar2, 1);
        Mat_VarFree(matvar2);
        Mat_VarFree(matvar);
    }

    return err;
}

static int
test_cell_api_set()
{
    size_t dims[2];
    const double data[10] = {0, 1, 2, 3, 4, 5, 6, 7, 8, 9};
    matvar_t *cells[10], *matvar, *prev_cell;

    dims[0] = 2;
    dims[1] = 3;
    matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);
    dims[0] = 1;
    dims[1] = 1;
    cells[0] = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data, MAT_F_DONT_COPY_DATA);
    cells[1] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 1, MAT_F_DONT_COPY_DATA);
    cells[2] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 2, MAT_F_DONT_COPY_DATA);
    cells[3] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 3, MAT_F_DONT_COPY_DATA);
    cells[4] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 4, MAT_F_DONT_COPY_DATA);
    cells[5] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 5, MAT_F_DONT_COPY_DATA);
    cells[6] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 6, MAT_F_DONT_COPY_DATA);
    cells[7] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 7, MAT_F_DONT_COPY_DATA);
    cells[8] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 8, MAT_F_DONT_COPY_DATA);
    cells[9] =
        Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data + 9, MAT_F_DONT_COPY_DATA);
    Mat_VarSetCell(matvar, 0, cells[0]);
    Mat_VarSetCell(matvar, 1, cells[1]);
    Mat_VarSetCell(matvar, 2, cells[2]);
    Mat_VarSetCell(matvar, 3, cells[3]);
    Mat_VarSetCell(matvar, 4, cells[4]);
    Mat_VarSetCell(matvar, 5, cells[5]);
    Mat_VarSetCell(matvar, 6, cells[6]);
    Mat_VarPrint(matvar, 1);
    /* Change the first row */
    prev_cell = Mat_VarSetCell(matvar, 0, cells[7]);
    if ( prev_cell != cells[0] ) {
        fprintf(stderr, "Previous cell element is not expected element\n");
        Mat_VarFree(matvar);
        return 1;
    }
    Mat_VarFree(prev_cell);
    prev_cell = Mat_VarSetCell(matvar, 2, cells[8]);
    if ( prev_cell != cells[2] ) {
        fprintf(stderr, "Previous cell element is not expected element\n");
        Mat_VarFree(matvar);
        return 1;
    }
    Mat_VarFree(prev_cell);
    prev_cell = Mat_VarSetCell(matvar, 4, cells[9]);
    if ( prev_cell != cells[4] ) {
        fprintf(stderr, "Previous cell element is not expected element\n");
        Mat_VarFree(matvar);
        return 1;
    }
    Mat_VarFree(prev_cell);
    Mat_VarPrint(matvar, 1);
    Mat_VarFree(matvar);

    return 0;
}

static int
test_cell_api_getlinear(void)
{
    size_t dims[2], i;
    double r[4] = {0, 1, 2, 3}, c[4] = {4, 5, 6, 7};
    mat_complex_split_t z[4];
    matvar_t *matvar, **cells;

    dims[0] = 3;
    dims[1] = 4;
    matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 2, dims, NULL, 0);
    dims[0] = 1;
    dims[1] = 1;
    for ( i = 0; i < 4; i++ ) {
        matvar_t *cell =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, r + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetCell(matvar, 3 * i, cell);
        cell =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, c + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetCell(matvar, 3 * i + 1, cell);
        z[i].Re = r + i;
        z[i].Im = c + i;
        cell = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, z + i,
                             MAT_F_COMPLEX | MAT_F_DONT_COPY_DATA);
        Mat_VarSetCell(matvar, 3 * i + 2, cell);
    }
    /* Get the first row */
    cells = Mat_VarGetCellsLinear(matvar, 0, 3, 4);
    if ( NULL != cells ) {
        for ( i = 0; i < 4; i++ )
            Mat_VarPrint(cells[i], 1);
        free(cells);
    }

    /* Get the second row */
    cells = Mat_VarGetCellsLinear(matvar, 1, 3, 4);
    if ( NULL != cells ) {
        for ( i = 0; i < 4; i++ )
            Mat_VarPrint(cells[i], 1);
        free(cells);
    }
    /* Get the third row */
    cells = Mat_VarGetCellsLinear(matvar, 2, 3, 4);
    if ( NULL != cells ) {
        for ( i = 0; i < 4; i++ )
            Mat_VarPrint(cells[i], 1);
        free(cells);
    }
    /* Get the middle two columns */
    cells = Mat_VarGetCellsLinear(matvar, 3, 1, 6);
    if ( NULL != cells ) {
        for ( i = 0; i < 6; i++ )
            Mat_VarPrint(cells[i], 1);
        free(cells);
    }

    Mat_VarFree(matvar);
    return 0;
}

static int
test_cell_api_getcells(void)
{
    size_t dims[4];
    int i, start[4], stride[4], edge[4];
    double x[360] = {
        0,
    };
    matvar_t *matvar, **matvar2;

    dims[0] = 3;
    dims[1] = 4;
    dims[2] = 5;
    dims[3] = 6;
    matvar = Mat_VarCreate("a", MAT_C_CELL, MAT_T_CELL, 4, dims, NULL, 0);

    dims[0] = 1;
    dims[1] = 1;

    for ( i = 0; i < 360; i++ ) {
        matvar_t *cell;
        x[i] = i + 1;
        cell =
            Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, x + i, MAT_F_DONT_COPY_DATA);
        Mat_VarSetCell(matvar, i, cell);
    }

    /* Read a(2,2:3,1:2:5,2:4:end) - MATLAB 1-relative indices */
    start[0] = 1;
    start[1] = 1;
    start[2] = 0;
    start[3] = 1;
    stride[0] = 0;
    stride[1] = 1;
    stride[2] = 2;
    stride[3] = 4;
    edge[0] = 1;
    edge[1] = 2;
    edge[2] = 3;
    edge[3] = 2;
    matvar2 = Mat_VarGetCells(matvar, start, stride, edge);
    if ( NULL != matvar2 ) {
        for ( i = 0; i < 12; i++ )
            Mat_VarPrint(matvar2[i], 1);
        free(matvar2);
    }
    Mat_VarFree(matvar);

    /* Index a rank 1 cell array with 1-element start/stride/edge arrays */
    {
        size_t dims1[1] = {4};
        int start1[1] = {1}, stride1[1] = {2}, edge1[1] = {2};
        matvar = Mat_VarCreate("b", MAT_C_CELL, MAT_T_CELL, 1, dims1, NULL, 0);
        for ( i = 0; i < 4; i++ ) {
            matvar_t *cell = Mat_VarCreate(NULL, MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, x + i,
                                           MAT_F_DONT_COPY_DATA);
            Mat_VarSetCell(matvar, i, cell);
        }
        matvar2 = Mat_VarGetCells(matvar, start1, stride1, edge1);
        if ( NULL != matvar2 ) {
            for ( i = 0; i < 2; i++ )
                Mat_VarPrint(matvar2[i], 1);
            free(matvar2);
        }
        Mat_VarFree(matvar);
    }

    return 0;
}

static int
test_get_struct_field(const char *file, const char *structname, const char *fieldname)
{
    mat_t *mat;
    int index = 1, err = 0;

    mat = Mat_Open(file, MAT_ACC_RDONLY);
    if ( mat ) {
        matvar_t *matvar = Mat_VarRead(mat, (char *)structname);
        if ( matvar ) {
            const matvar_t *field;
            switch ( *fieldname ) {
                case '0':
                case '1':
                case '2':
                case '3':
                case '4':
                case '5':
                case '6':
                case '7':
                case '8':
                case '9':
                    index = (int)strtol(fieldname, NULL, 10);
                    field = Mat_VarGetStructField(matvar, &index, MAT_BY_INDEX, 0);
                    err = (field == NULL) ? 1 : 0;
                    if ( !err )
                        Mat_VarPrint(field, 0);
                    break;
                default:
                    field = Mat_VarGetStructField(matvar, (void *)fieldname, MAT_BY_NAME, 0);
                    err = (field == NULL) ? 1 : 0;
                    if ( !err )
                        Mat_VarPrint(field, 0);
                    break;
            }
            Mat_VarFree(matvar);
        } else {
            err = 1;
        }
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_readslab(const char *file, const char *var, enum matio_classes matvar_class)
{
    const int start[3] = {0, 0, 0}, edge[3] = {2, 2, 1};
    int stride[3] = {1, 1, 1}, err = 0;
    mat_t *mat;
    matvar_t *matvar;

    mat = Mat_Open(file, MAT_ACC_RDONLY);
    if ( mat ) {
        matvar = Mat_VarReadInfo(mat, (char *)var);
        if ( matvar != NULL && matvar->class_type == MAT_C_STRUCT ) {
            int index = 2;
            matvar = Mat_VarGetStructField(matvar, (void *)&index, MAT_BY_INDEX, 0);
        }
        if ( matvar != NULL ) {
            matvar->class_type = matvar_class;
            stride[0] = matvar->dims[0] - 1;
            stride[1] = matvar->dims[1] - 1;
            switch ( matvar_class ) {
                case MAT_C_DOUBLE: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        double ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%g + %gi    %g + %gi\n%g + %gi    %g + %gi\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%g + %gi    %g + %gi\n%g + %gi    %g + %gi\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        double ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%g    %g\n%g    %g\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%g    %g\n%g    %g\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_SINGLE: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        float ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%g + %gi    %g + %gi\n%g + %gi    %g + %gi\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%g + %gi    %g + %gi\n%g + %gi    %g + %gi\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        float ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%g    %g\n%g    %g\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%g    %g\n%g    %g\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
#ifdef HAVE_MAT_INT64_T
                case MAT_C_INT64: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_int64_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
#if HAVE_INTTYPES_H
                        printf("%" PRIi64 " + %" PRIi64 "i    %" PRIi64 " + %" PRIi64
                               "i\n"
                               "%" PRIi64 " + %" PRIi64 "i    %" PRIi64 " + %" PRIi64 "i\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
#else
                        printf("%ld + %ldi    %ld + %ldi\n%ld + %ldi    %ld + %ldi\n", (long)ptr[0],
                               (long)pti[0], (long)ptr[2], (long)pti[2], (long)ptr[1], (long)pti[1],
                               (long)ptr[3], (long)pti[3]);
#endif
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
#if HAVE_INTTYPES_H
                        printf("%" PRIi64 " + %" PRIi64 "i    %" PRIi64 " + %" PRIi64
                               "i\n"
                               "%" PRIi64 " + %" PRIi64 "i    %" PRIi64 " + %" PRIi64 "i\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
#else
                        printf("%ld + %ldi    %ld + %ldi\n%ld + %ldi    %ld + %ldi\n", (long)ptr[0],
                               (long)pti[0], (long)ptr[2], (long)pti[2], (long)ptr[1], (long)pti[1],
                               (long)ptr[3], (long)pti[3]);
#endif
                    } else {
                        mat_int64_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
#if HAVE_INTTYPES_H
                        printf("%" PRIi64 "    %" PRIi64 "\n%" PRIi64 "    %" PRIi64 "\n", ptr[0],
                               ptr[2], ptr[1], ptr[3]);
#else
                        printf("%ld    %ld\n%ld    %ld\n", (long)ptr[0], (long)ptr[2], (long)ptr[1],
                               (long)ptr[3]);
#endif
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
#if HAVE_INTTYPES_H
                        printf("%" PRIi64 "    %" PRIi64 "\n%" PRIi64 "    %" PRIi64 "\n", ptr[0],
                               ptr[2], ptr[1], ptr[3]);
#else
                        printf("%ld    %ld\n%ld    %ld\n", (long)ptr[0], (long)ptr[2], (long)ptr[1],
                               (long)ptr[3]);
#endif
                    }
                    break;
                }
#endif
#ifdef HAVE_MAT_UINT64_T
                case MAT_C_UINT64: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_uint64_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
#if HAVE_INTTYPES_H
                        printf("%" PRIu64 " + %" PRIu64 "i    %" PRIu64 " + %" PRIu64
                               "i\n"
                               "%" PRIu64 " + %" PRIu64 "i    %" PRIu64 " + %" PRIu64 "i\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
#else
                        printf("%lu + %lui    %lu + %lui\n%lu + %lui    %lu + %lui\n",
                               (unsigned long)ptr[0], (unsigned long)pti[0], (unsigned long)ptr[2],
                               (unsigned long)pti[2], (unsigned long)ptr[1], (unsigned long)pti[1],
                               (unsigned long)ptr[3], (unsigned long)pti[3]);
#endif
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
#if HAVE_INTTYPES_H
                        printf("%" PRIu64 " + %" PRIu64 "i    %" PRIu64 " + %" PRIu64
                               "i\n"
                               "%" PRIu64 " + %" PRIu64 "i    %" PRIu64 " + %" PRIu64 "i\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
#else
                        printf("%lu + %lui    %lu + %lui\n%lu + %lui    %lu + %lui\n",
                               (unsigned long)ptr[0], (unsigned long)pti[0], (unsigned long)ptr[2],
                               (unsigned long)pti[2], (unsigned long)ptr[1], (unsigned long)pti[1],
                               (unsigned long)ptr[3], (unsigned long)pti[3]);
#endif
                    } else {
                        mat_uint64_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
#if HAVE_INTTYPES_H
                        printf("%" PRIu64 "    %" PRIu64 "\n%" PRIu64 "    %" PRIu64 "\n", ptr[0],
                               ptr[2], ptr[1], ptr[3]);
#else
                        printf("%lu    %lu\n%lu    %lu\n", (unsigned long)ptr[0],
                               (unsigned long)ptr[2], (unsigned long)ptr[1], (unsigned long)ptr[3]);
#endif
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
#if HAVE_INTTYPES_H
                        printf("%" PRIu64 "    %" PRIu64 "\n%" PRIu64 "    %" PRIu64 "\n", ptr[0],
                               ptr[2], ptr[1], ptr[3]);
#else
                        printf("%lu    %lu\n%lu    %lu\n", (unsigned long)ptr[0],
                               (unsigned long)ptr[2], (unsigned long)ptr[1], (unsigned long)ptr[3]);
#endif
                    }
                    break;
                }
#endif
                case MAT_C_INT32: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_int32_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%d + %di    %d + %di\n%d + %di    %d + %di\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%d + %di    %d + %di\n%d + %di    %d + %di\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_int32_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%d    %d\n%d    %d\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%d    %d\n%d    %d\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_UINT32: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_uint32_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%u + %ui    %u + %ui\n%u + %ui    %u + %ui\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%u + %ui    %u + %ui\n%u + %ui    %u + %ui\n", ptr[0], pti[0],
                               ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_uint32_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%u    %u\n%u    %u\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%u    %u\n%u    %u\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_INT16: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_int16_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%hd + %hdi    %hd + %hdi\n%hd + %hdi    %hd + %hdi\n", ptr[0],
                               pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%hd + %hdi    %hd + %hdi\n%hd + %hdi    %hd + %hdi\n", ptr[0],
                               pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_int16_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%hd    %hd\n%hd    %hd\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%hd    %hd\n%hd    %hd\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_UINT16: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_uint16_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%hu + %hui    %hu + %hui\n%hu + %hui    %hu + %hui\n", ptr[0],
                               pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%hu + %hui    %hu + %hui\n%hu + %hui    %hu + %hui\n", ptr[0],
                               pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_uint16_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%hu    %hu\n%hu    %hu\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%hu    %hu\n%hu    %hu\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_INT8: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_int8_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%hhd + %hhdi    %hhd + %hhdi\n%hhd + %hhdi    %hhd + %hhdi\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%hhd + %hhdi    %hhd + %hhdi\n%hhd + %hhdi    %hhd + %hhdi\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_int8_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%hhd    %hhd\n%hhd    %hhd\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%hhd    %hhd\n%hhd    %hhd\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                case MAT_C_UINT8: {
                    if ( matvar->isComplex ) {
                        mat_complex_split_t c;
                        mat_uint8_t ptr[4], pti[4];
                        c.Re = ptr;
                        c.Im = pti;
                        err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                        printf("%hhu + %hhui    %hhu + %hhui\n%hhu + %hhui    %hhu + %hhui\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, &c, start, stride, edge);
                            }
                        }
                        printf("%hhu + %hhui    %hhu + %hhui\n%hhu + %hhui    %hhu + %hhui\n",
                               ptr[0], pti[0], ptr[2], pti[2], ptr[1], pti[1], ptr[3], pti[3]);
                    } else {
                        mat_uint8_t ptr[4];
                        err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                        printf("%hhu    %hhu\n%hhu    %hhu\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                        if ( MAT_FT_MAT73 != mat->version ) {
                            size_t *tmp = realloc(matvar->dims, 3 * sizeof(size_t));
                            if ( NULL != tmp ) {
                                matvar->rank++;
                                matvar->dims = tmp;
                                matvar->dims[2] = 1;
                                err += Mat_VarReadData(mat, matvar, ptr, start, stride, edge);
                            }
                        }
                        printf("%hhu    %hhu\n%hhu    %hhu\n", ptr[0], ptr[2], ptr[1], ptr[3]);
                    }
                    break;
                }
                default:
                    err = 1;
            }
            Mat_VarFree(matvar);
        } else {
            err = 1;
        }
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_writenan(void)
{
    int err = 0, i;
    const size_t dims[2] = {5, 5};
    double data[25] = {
        0.0,
    };
    double zero = 0.0;
    mat_t *mat;

    for ( i = 0; i < 25; i++ )
        data[i] = i + 1;

    for ( i = 0; i < 25; i += 6 )
        // cppcheck-suppress duplicateExpression
        data[i] = 0.0 / zero;

    mat = Mat_CreateVer("test_writenan.mat", NULL, mat_file_ver);
    if ( mat != NULL ) {
        matvar_t *matvar =
            Mat_VarCreate("d", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, matvar, MAT_COMPRESSION_NONE);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_writeinf(const char *output_name)
{
    int err = 0, i;
    const size_t dims[2] = {5, 5};
    double data[25] = {
        0.0,
    };
    double zero = 0.0;
    mat_t *mat;

    for ( i = 0; i < 25; i++ )
        data[i] = i + 1;

    for ( i = 0; i < 25; i += 6 )
        data[i] = 1.0 / zero;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( mat != NULL ) {
        matvar_t *matvar =
            Mat_VarCreate("d", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, data, MAT_F_DONT_COPY_DATA);
        Mat_VarWrite(mat, matvar, MAT_COMPRESSION_NONE);
        Mat_VarFree(matvar);
        Mat_Close(mat);
    } else {
        err = 1;
    }
    return err;
}

static int
test_write_sparse(enum matio_classes matvar_class, const char *output_name)
{
    int err = 0;
    const size_t dims[2] = {5, 10};
    mat_uint32_t ir[25] = {0, 4, 1, 2, 3, 0, 4, 1, 2, 3, 0, 4, 1,
                           2, 3, 0, 4, 1, 2, 3, 0, 4, 1, 2, 3};
    mat_uint32_t jc[11] = {0, 2, 5, 7, 10, 12, 15, 17, 20, 22, 25};
    mat_t *mat;
    matvar_t *matvar;
    mat_sparse_t sparse = {
        0,
    };
    enum matio_types data_type = MAT_T_UNKNOWN;
    double d[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                    28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    float f[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                   28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_int32_t i32[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                           28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_uint32_t ui32[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                             28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_int16_t i16[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                           28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_uint16_t ui16[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                             28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_int8_t i8[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                         28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
    mat_uint8_t ui8[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                           28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                           28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                             28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49};
#endif

    sparse.nzmax = 25;
    sparse.nir = 25;
    sparse.ir = ir;
    sparse.njc = 11;
    sparse.jc = jc;
    sparse.ndata = 25;
    sparse.data = NULL;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat )
        return 1;

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            sparse.data = d;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            sparse.data = f;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            sparse.data = i64;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            sparse.data = ui64;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            sparse.data = i32;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            sparse.data = ui32;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            sparse.data = i16;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            sparse.data = ui16;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            sparse.data = i8;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            sparse.data = ui8;
            data_type = MAT_T_UINT8;
            break;
        default:
            err = 1;
            break;
    }

    if ( NULL != sparse.data ) {
        matvar = Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, &sparse,
                               MAT_F_DONT_COPY_DATA);
        if ( matvar != NULL ) {
            matvar_t *matvar2;

            matvar2 =
                Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, matvar->data, 0);
            Mat_VarFree(matvar);
            if ( matvar2 != NULL ) {
                Mat_VarWrite(mat, matvar2, compression);
                Mat_VarFree(matvar2);
            } else {
                Mat_Critical("test_write_sparse: Couldn't create matlab variable");
                err = 1;
            }
        } else {
            Mat_Critical("test_write_sparse: Couldn't create matlab variable");
            err = 1;
        }
    } else {
        err = 1;
    }

    Mat_Close(mat);

    return err;
}

static int
test_write_complex_sparse(enum matio_classes matvar_class, const char *output_name)
{
    int err = 0;
    const size_t dims[2] = {5, 10};
    mat_uint32_t ir[25] = {0, 4, 1, 2, 3, 0, 4, 1, 2, 3, 0, 4, 1,
                           2, 3, 0, 4, 1, 2, 3, 0, 4, 1, 2, 3};
    mat_uint32_t jc[11] = {0, 2, 5, 7, 10, 12, 15, 17, 20, 22, 25};
    mat_t *mat;
    matvar_t *matvar;
    mat_sparse_t sparse = {
        0,
    };
    mat_complex_split_t z = {NULL, NULL};
    enum matio_types data_type = MAT_T_UNKNOWN;
    double d_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                         28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
           d_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                         78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    float f_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                        28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
          f_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                        78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_int32_t i32_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                i32_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_uint32_t ui32_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                  28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                 ui32_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                  78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_int16_t i16_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                i16_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_uint16_t ui16_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                  28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                 ui16_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                  78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_int8_t i8_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                              28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
               i8_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                              78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
    mat_uint8_t ui8_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                ui8_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
#ifdef HAVE_MAT_INT64_T
    mat_int64_t i64_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                i64_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
#endif
#ifdef HAVE_MAT_UINT64_T
    mat_uint64_t ui64_real[25] = {1,  5,  7,  8,  9,  11, 15, 17, 18, 19, 21, 25, 27,
                                  28, 29, 31, 35, 37, 38, 39, 41, 45, 47, 48, 49},
                 ui64_imag[25] = {51, 55, 57, 58, 59, 61, 65, 67, 68, 69, 71, 75, 77,
                                  78, 79, 81, 85, 87, 88, 89, 91, 95, 97, 98, 99};
#endif

    sparse.nzmax = 25;
    sparse.nir = 25;
    sparse.ir = ir;
    sparse.njc = 11;
    sparse.jc = jc;
    sparse.ndata = 25;
    sparse.data = NULL;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat )
        return 1;

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            z.Re = d_real;
            z.Im = d_imag;
            sparse.data = &z;
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            z.Re = f_real;
            z.Im = f_imag;
            sparse.data = &z;
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            z.Re = i64_real;
            z.Im = i64_imag;
            sparse.data = &z;
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            z.Re = ui64_real;
            z.Im = ui64_imag;
            sparse.data = &z;
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            z.Re = i32_real;
            z.Im = i32_imag;
            sparse.data = &z;
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            z.Re = ui32_real;
            z.Im = ui32_imag;
            sparse.data = &z;
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            z.Re = i16_real;
            z.Im = i16_imag;
            sparse.data = &z;
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            z.Re = ui16_real;
            z.Im = ui16_imag;
            sparse.data = &z;
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            z.Re = i8_real;
            z.Im = i8_imag;
            sparse.data = &z;
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            z.Re = ui8_real;
            z.Im = ui8_imag;
            sparse.data = &z;
            data_type = MAT_T_UINT8;
            break;
        default:
            err = 1;
            break;
    }

    if ( NULL != sparse.data ) {
        matvar = Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, &sparse,
                               MAT_F_COMPLEX | MAT_F_DONT_COPY_DATA);
        if ( matvar != NULL ) {
            matvar_t *matvar2;

            matvar2 = Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, matvar->data,
                                    MAT_F_COMPLEX);
            Mat_VarFree(matvar);
            if ( matvar2 != NULL ) {
                Mat_VarWrite(mat, matvar2, compression);
                Mat_VarFree(matvar2);
            } else {
                Mat_Critical(
                    "test_write_complex_sparse: Couldn't create "
                    "matlab variable");
                err = 1;
            }
        } else {
            Mat_Critical(
                "test_write_complex_sparse: Couldn't create "
                "matlab variable");
            err = 1;
        }
    } else {
        err = 1;
    }

    Mat_Close(mat);

    return err;
}

static int
test_write_allzero_sparse(enum matio_classes matvar_class, const char *output_name)
{
    int err = 0;
    const size_t dims[2] = {5, 10};
    mat_uint32_t jc[11] = {0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0};
    mat_t *mat;
    matvar_t *matvar;
    mat_sparse_t sparse = {
        0,
    };
    enum matio_types data_type = MAT_T_UNKNOWN;

    sparse.nzmax = 1;
    sparse.nir = 0;
    sparse.ir = NULL;
    sparse.njc = 11;
    sparse.jc = jc;
    sparse.ndata = 0;
    sparse.data = NULL;

    mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
    if ( !mat )
        return 1;

    switch ( matvar_class ) {
        case MAT_C_DOUBLE:
            data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_SINGLE:
            data_type = MAT_T_SINGLE;
            break;
#ifdef HAVE_MAT_INT64_T
        case MAT_C_INT64:
            data_type = MAT_T_INT64;
            break;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_C_UINT64:
            data_type = MAT_T_UINT64;
            break;
#endif
        case MAT_C_INT32:
            data_type = MAT_T_INT32;
            break;
        case MAT_C_UINT32:
            data_type = MAT_T_UINT32;
            break;
        case MAT_C_INT16:
            data_type = MAT_T_INT16;
            break;
        case MAT_C_UINT16:
            data_type = MAT_T_UINT16;
            break;
        case MAT_C_INT8:
            data_type = MAT_T_INT8;
            break;
        case MAT_C_UINT8:
            data_type = MAT_T_UINT8;
            break;
        default:
            err = 1;
            break;
    }

    if ( NULL == sparse.data ) {
        matvar = Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, &sparse,
                               MAT_F_DONT_COPY_DATA);
        if ( matvar != NULL ) {
            matvar_t *matvar2;

            matvar2 =
                Mat_VarCreate("sparse_matrix", MAT_C_SPARSE, data_type, 2, dims, matvar->data, 0);
            Mat_VarFree(matvar);
            if ( matvar2 != NULL ) {
                Mat_VarWrite(mat, matvar2, compression);
                Mat_VarFree(matvar2);
            } else {
                Mat_Critical("test_write_allzero_sparse: Couldn't create matlab variable");
                err = 1;
            }
        } else {
            Mat_Critical("test_write_allzero_sparse: Couldn't create matlab variable");
            err = 1;
        }
    } else {
        err = 1;
    }

    Mat_Close(mat);

    return err;
}

static int
test_delete(char *file, const char *name)
{
    int err = 0;
    mat_t *mat;

    mat = Mat_Open(file, MAT_ACC_RDWR);
    if ( mat != NULL ) {
        err = Mat_VarDelete(mat, name);
        Mat_Close(mat);
    } else {
        Mat_Critical("MAT file %s doesn't exist", file);
        err = 1;
    }
    return err;
}

static int
test_directory(char *file)
{
    int err = 0;
    mat_t *mat;

    mat = Mat_Open(file, MAT_ACC_RDONLY);
    if ( NULL != mat ) {
        size_t n1;
        char *const *dir = Mat_GetDir(mat, &n1);
        if ( NULL != dir ) {
            size_t i, n2 = n1 + 1;
            for ( i = 0; i < n1; ++i ) {
                if ( NULL != dir[i] ) {
                    printf("%s\n", dir[i]);
                } else {
                    printf("\n");
                }
            }
            (void)Mat_GetDir(mat, &n2);
            err = n1 != n2;
        } else {
            err = 1;
        }
        if ( 0 != strcmp(file, Mat_GetFilename(mat)) ) {
            err++;
        }
        if ( MAT_ACC_RDONLY != Mat_GetFileAccessMode(mat) ) {
            err++;
        }
        if ( MAT_FT_UNDEFINED == Mat_GetVersion(mat) ) {
            err++;
        }
        {
            const char *header = Mat_GetHeader(mat);
            if ( NULL != header && strlen(header) > 128 ) {
                err++;
            }
        }
        Mat_Close(mat);
    } else {
        Mat_Critical("MAT file %s doesn't exist", file);
        err = 1;
    }
    return err;
}

int
main(int argc, char *argv[])
{
    const char *prog_name = "test_mat";
    int c, k, err = 0, ntests = 0, dim_append = 0;
    mat_t *mat;
    matvar_t *matvar;
    enum matio_classes matvar_class = MAT_C_DOUBLE;
    const char *output_name = NULL;
    int version[3];

    Mat_GetLibraryVersion(version, version + 1, version + 2);
    if ( MATIO_MAJOR_VERSION != version[0] || MATIO_MINOR_VERSION != version[1] ||
         MATIO_RELEASE_LEVEL != version[2] ) {
        fprintf(stderr, "matio version in header does not match runtime version\n");
        return EXIT_FAILURE;
    }

    Mat_LogInit(prog_name);
    Mat_SetDebug(1);

    while ( (c = getopt_long(argc, argv, optstring, options, NULL)) != EOF ) {
        switch ( c ) {
            case 'a':
                dim_append = (int)strtol(optarg, NULL, 10);
                break;
            case 'c':
                if ( !strcmp(optarg, "double") )
                    matvar_class = MAT_C_DOUBLE;
                else if ( !strcmp(optarg, "single") )
                    matvar_class = MAT_C_SINGLE;
                else if ( !strcmp(optarg, "int64") )
                    matvar_class = MAT_C_INT64;
                else if ( !strcmp(optarg, "uint64") )
                    matvar_class = MAT_C_UINT64;
                else if ( !strcmp(optarg, "int32") )
                    matvar_class = MAT_C_INT32;
                else if ( !strcmp(optarg, "uint32") )
                    matvar_class = MAT_C_UINT32;
                else if ( !strcmp(optarg, "int16") )
                    matvar_class = MAT_C_INT16;
                else if ( !strcmp(optarg, "uint16") )
                    matvar_class = MAT_C_UINT16;
                else if ( !strcmp(optarg, "int8") )
                    matvar_class = MAT_C_INT8;
                else if ( !strcmp(optarg, "uint8") )
                    matvar_class = MAT_C_UINT8;
                else {
                    fprintf(stderr, "Unrecognized MAT variable class '%s'", optarg);
                    exit(EXIT_FAILURE);
                }
                break;
            case 'o':
                output_name = optarg;
                break;
            case 'v':
                if ( !strcmp(optarg, "5") ) {
                    mat_file_ver = MAT_FT_MAT5;
                } else if ( !strcmp(optarg, "7.3") ) {
                    mat_file_ver = MAT_FT_MAT73;
                } else if ( !strcmp(optarg, "4") ) {
                    mat_file_ver = MAT_FT_MAT4;
                } else {
                    fprintf(stderr, "Unrecognized MAT file version %s", argv[2]);
                    exit(EXIT_FAILURE);
                }
                break;
            case 'H':
                Mat_Help(helpstr);
                /* Note: Mat_Help() calls exit() */
            case 'L':
                Mat_Help(helptestsstr);
                /* Note: Mat_Help() calls exit() */
            case 'T':
                help_test(optarg);
                /* Note: help_test() calls exit() */
            case 'V':
                printf(
                    "%s %s\nWritten by Christopher Hulbert\n\n"
                    "Copyright(C) 2015-2026, The matio contributors\n"
                    "Copyright(C) 2006-2014, Christopher C. Hulbert\n",
                    prog_name, PACKAGE_VERSION);
                exit(EXIT_SUCCESS);
            case 'z':
                compression = MAT_COMPRESSION_ZLIB;
                break;
            case '?':
                exit(EXIT_FAILURE);
            default:
                printf("%c not a valid option\n", c);
                break;
        }
    }

    for ( k = optind; k < argc; ) {
        if ( !strcasecmp(argv[k], "copy") ) {
            mat_t *mat2;
            k++;
            if ( NULL == output_name )
                output_name = "test_mat_copy.mat";
            mat = Mat_CreateVer(output_name, NULL, mat_file_ver);
            if ( NULL == mat )
                err++;
            mat2 = Mat_Open(argv[k++], MAT_ACC_RDONLY);
            if ( NULL == mat2 )
                err++;
            if ( NULL != mat && NULL != mat2 ) {
                while ( NULL != (matvar = Mat_VarReadNext(mat2)) ) {
                    matvar_t *copy = Mat_VarDuplicate(matvar, 1);
                    Mat_VarFree(matvar);
                    if ( NULL != copy ) {
                        /* Skip variables that cannot be written, e.g. objects */
                        int write_err = dim_append
                                            ? Mat_VarWriteAppend(mat, copy, compression, dim_append)
                                            : Mat_VarWrite(mat, copy, compression);
                        if ( MATIO_E_NO_ERROR != write_err &&
                             MATIO_E_OPERATION_NOT_SUPPORTED != write_err )
                            err++;
                        Mat_VarFree(copy);
                    } else {
                        err++;
                    }
                }
            }
            if ( NULL != mat2 )
                Mat_Close(mat2);
            if ( NULL != mat )
                Mat_Close(mat);
            ntests++;
        } else if ( !strcasecmp(argv[k], "delete") ) {
            k++;
            err += test_delete(argv[k], argv[k + 1]);
            k += 2;
            ntests++;
        } else if ( !strcasecmp(argv[k], "directory") ) {
            k++;
            redirect_output(output_name);
            err += test_directory(argv[k++]);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_1d_logical") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_1d_logical.mat";
            err += test_write_1d_logical(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_2d_logical") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_2d_logical.mat";
            err += test_write_2d_logical(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_1d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_1d_numeric.mat";
            err += test_write_1d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_2d_numeric.mat";
            err += test_write_2d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_complex_1d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_complex_1d_numeric.mat";
            err += test_write_complex_1d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_complex_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_complex_2d_numeric.mat";
            err += test_write_complex_2d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_empty_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_empty_2d_numeric.mat";
            err += test_write_empty_2d_numeric(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_1d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_1d.mat";
            err += test_write_char_1d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_2d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_2d.mat";
            err += test_write_char_2d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_unicode_1d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_unicode_1d.mat";
            err += test_write_char_unicode_1d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_unicode_2d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_unicode_2d.mat";
            err += test_write_char_unicode_2d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_utf8_1d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_utf8_1d.mat";
            err += test_write_char_utf8_1d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_char_utf8_2d") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_char_utf8_2d.mat";
            err += test_write_char_utf8_2d(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "writenull") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_null.mat";
            err += test_write_null(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "writenan") ) {
            k++;
            err += test_writenan();
            ntests++;
        } else if ( !strcasecmp(argv[k], "writeinf") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_writeinf.mat";
            err += test_writeinf(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "read_truncated") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_read_truncated.mat";
            err += test_read_truncated(output_name, 0, 1024);
            err += test_read_truncated(output_name, 1, 1024);
            err += test_read_truncated(output_name, 2, 1024);
            err += test_read_truncated(output_name, 1, 8192);
            err += test_read_truncated(output_name, 2, 8192);
            ntests++;
        } else if ( !strcasecmp(argv[k], "open_truncated") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_open_truncated.mat";
            err += test_open_truncated(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_errors") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_errors.mat";
            err += test_write_errors(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "readvar") ) {
            k++;
            if ( argc < 4 ) {
                Mat_Critical("Must specify the input file and variable respectively");
                err++;
            } else {
                err += test_readvar(argv[k], argv[k + 1], output_name);
                k += 2;
            }
            ntests++;
        } else if ( !strcasecmp(argv[k], "readdata") ) {
            k++;
            if ( argc - k < 2 ) {
                Mat_Critical("Must specify the input file and variable respectively");
                err++;
            } else {
                err += test_readdata(argv[k], argv[k + 1]);
                k += 2;
            }
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_struct_2d_logical") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_struct_2d_logical.mat";
            err += test_write_struct_2d_logical(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_struct_char") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_struct_char.mat";
            err += test_write_struct_char(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_struct_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_struct_2d_numeric.mat";
            err += test_write_struct_2d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_struct_complex_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_struct_complex_2d_numeric.mat";
            err += test_write_struct_complex_2d_numeric(matvar_class, output_name, dim_append);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_empty_struct") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_empty_struct.mat";
            err += test_write_empty_struct(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_after_failure") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_after_failure.mat";
            err += test_write_after_failure(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_cell_2d_logical") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_cell_2d_logical.mat";
            err += test_write_cell_2d_logical(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_cell_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_cell_2d_numeric.mat";
            err += test_write_cell_2d_numeric(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_cell_complex_2d_numeric") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_cell_complex_2d_numeric.mat";
            err += test_write_cell_complex_2d_numeric(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_empty_cell") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_empty_cell.mat";
            err += test_write_empty_cell(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_cell_empty_struct") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_cell_empty_struct.mat";
            err += test_write_cell_empty_struct(output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_create") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_create();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_create_null_field") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_create_null_field();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_setfield") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_setfield();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_getfieldnames") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_getfieldnames();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_addfield") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_addfield();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_getlinear") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_getlinear();
            ntests++;
        } else if ( !strcasecmp(argv[k], "struct_api_get") ) {
            k++;
            redirect_output(output_name);
            err += test_struct_api_get();
            ntests++;
        } else if ( !strcasecmp(argv[k], "var_api_create_overflow_dims") ) {
            k++;
            redirect_output(output_name);
            err += test_var_api_create_overflow_dims();
            ntests++;
        } else if ( !strcasecmp(argv[k], "var_api_create_negative_rank") ) {
            k++;
            redirect_output(output_name);
            err += test_var_api_create_negative_rank();
            ntests++;
        } else if ( !strcasecmp(argv[k], "var_api_create_null_fieldname") ) {
            k++;
            redirect_output(output_name);
            err += test_var_api_create_null_fieldname();
            ntests++;
        } else if ( !strcasecmp(argv[k], "cell_api_set") ) {
            k++;
            redirect_output(output_name);
            err += test_cell_api_set();
            ntests++;
        } else if ( !strcasecmp(argv[k], "cell_api_getlinear") ) {
            k++;
            redirect_output(output_name);
            err += test_cell_api_getlinear();
            ntests++;
        } else if ( !strcasecmp(argv[k], "cell_api_getcells") ) {
            k++;
            redirect_output(output_name);
            err += test_cell_api_getcells();
            ntests++;
        } else if ( !strcasecmp(argv[k], "getstructfield") ) {
            k++;
            if ( argc - k < 3 ) {
                Mat_Critical(
                    "Must specify the input file, structure name, "
                    "and field name/index");
                err++;
            } else {
                redirect_output(output_name);
                err += test_get_struct_field(argv[k], argv[k + 1], argv[k + 2]);
                k += 3;
            }
            ntests++;
        } else if ( !strcasecmp(argv[k], "readvarinfo") ) {
            k++;
            mat = Mat_Open(argv[k++], MAT_ACC_RDONLY);
            if ( mat ) {
                matvar = Mat_VarReadInfo(mat, argv[k++]);
                if ( matvar ) {
                    Mat_VarPrint(matvar, 0);
                    Mat_VarFree(matvar);
                }
                Mat_Close(mat);
            } else {
                k++;
                err++;
            }
            ntests++;
        } else if ( !strcasecmp(argv[k], "readslab") ) {
            k++;
            redirect_output(output_name);
            test_readslab(argv[k], argv[k + 1], matvar_class);
            k += 2;
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_sparse") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_sparse.mat";
            err += test_write_sparse(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_complex_sparse") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_sparse_complex.mat";
            err += test_write_complex_sparse(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "write_allzero_sparse") ) {
            k++;
            if ( NULL == output_name )
                output_name = "test_write_allzero_sparse.mat";
            err += test_write_allzero_sparse(matvar_class, output_name);
            ntests++;
        } else if ( !strcasecmp(argv[k], "ind2sub") ) {
            size_t *subs;
            const size_t dims[3] = {256, 256, 124};
            redirect_output(output_name);
            subs = Mat_CalcSubscripts2(3, dims, 18921 - 1);
            Mat_Message("(%" SIZE_T_FMTSTR ",%" SIZE_T_FMTSTR ",%" SIZE_T_FMTSTR ")", subs[0],
                        subs[1], subs[2]);
            free(subs);
            k++;
            ntests++;
        } else if ( !strcasecmp(argv[k], "sub2ind") ) {
            const size_t dims[3] = {256, 256, 124};
            const size_t index[3] = {233, 74, 1};
            size_t linear_index = 0;
            redirect_output(output_name);
            err += Mat_CalcSingleSubscript2(3, dims, index, &linear_index);
            Mat_Message("%" SIZE_T_FMTSTR, linear_index);
            k++;
            ntests++;
        } else if ( !strcasecmp(argv[k], "reshape32x32x32") ) {
            k++;
            mat = Mat_Open(argv[k++], MAT_ACC_RDONLY);
            if ( NULL != mat ) {
                matvar = Mat_VarRead(mat, argv[k++]);
                if ( matvar ) {
                    if ( matvar->rank == 3 && matvar->dims[0] == 32 && matvar->dims[1] == 32 &&
                         matvar->dims[2] == 32 ) {
                        mat_t *mat2;
                        matvar->rank = 2;
                        matvar->dims[0] = 128;
                        matvar->dims[1] = 256;
                        matvar->dims[2] = 1;
                        if ( NULL == output_name )
                            output_name = "test_write_reshape32x32x32.mat";
                        mat2 = Mat_CreateVer(output_name, NULL, mat_file_ver);
                        if ( NULL != mat2 ) {
                            err += Mat_VarWrite(mat2, matvar, compression);
                            Mat_Close(mat2);
                        }
                    }
                    Mat_VarFree(matvar);
                }
                Mat_Close(mat);
            }
            ntests++;
        } else {
            Mat_Critical("Unrecognized test %s", argv[k]);
            err = 1;
            break;
        }
    }

    return err;
}
