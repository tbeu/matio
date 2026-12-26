/*
 * Regression test for nested cell and struct variables exceeding the
 * maximum nesting depth (issue #350).
 */

#include "matioConfig.h"
#include "matio.h"

#include <stdio.h>
#include <stdlib.h>
#include <string.h>

#define NEST_LEVELS 200

static matvar_t *
create_nested_cell(void)
{
    size_t dims[2] = {1, 1};
    double value = 1.0;
    matvar_t *var;
    int i;

    var = Mat_VarCreate("leaf", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, &value, 0);
    if ( var == NULL )
        return NULL;

    for ( i = 0; i < NEST_LEVELS; i++ ) {
        const char *name = (i == NEST_LEVELS - 1) ? "nested_cell" : NULL;
        matvar_t *parent = Mat_VarCreate(name, MAT_C_CELL, MAT_T_CELL, 2, dims, &var, 0);
        if ( parent == NULL ) {
            Mat_VarFree(var);
            return NULL;
        }
        var = parent;
    }

    return var;
}

static matvar_t *
create_nested_struct(void)
{
    size_t dims[2] = {1, 1};
    double value = 1.0;
    matvar_t *var;
    int i;

    var = Mat_VarCreate("f", MAT_C_DOUBLE, MAT_T_DOUBLE, 2, dims, &value, 0);
    if ( var == NULL )
        return NULL;

    for ( i = 0; i < NEST_LEVELS; i++ ) {
        const char *name = (i == NEST_LEVELS - 1) ? "nested_struct" : "f";
        matvar_t *fields[2];
        matvar_t *parent;

        fields[0] = var;
        fields[1] = NULL;
        parent = Mat_VarCreate(name, MAT_C_STRUCT, MAT_T_STRUCT, 2, dims, fields, 0);
        if ( parent == NULL ) {
            Mat_VarFree(var);
            return NULL;
        }
        var = parent;
    }

    return var;
}

static int
write_nested(const char *filename, matvar_t *var, enum matio_compression compress)
{
    mat_t *mat;
    int err;

    mat = Mat_CreateVer(filename, NULL, MAT_FT_MAT5);
    if ( mat == NULL ) {
        fprintf(stderr, "Could not create %s\n", filename);
        Mat_VarFree(var);
        return EXIT_FAILURE;
    }

    err = Mat_VarWrite(mat, var, compress);
    Mat_VarFree(var);
    Mat_Close(mat);
    if ( err ) {
        fprintf(stderr, "Could not write %s\n", filename);
        return EXIT_FAILURE;
    }

    return EXIT_SUCCESS;
}

static int
write_case(const char *type, enum matio_compression compress)
{
    matvar_t *var;
    const char *filename;

    if ( strcmp(type, "cell") == 0 ) {
        filename = compress == MAT_COMPRESSION_ZLIB ? "issue350_nested_cell_zlib.mat"
                                                    : "issue350_nested_cell.mat";
        var = create_nested_cell();
    } else {
        filename = compress == MAT_COMPRESSION_ZLIB ? "issue350_nested_struct_zlib.mat"
                                                    : "issue350_nested_struct.mat";
        var = create_nested_struct();
    }

    if ( var == NULL )
        return EXIT_FAILURE;

    return write_nested(filename, var, compress);
}

int
main(int argc, char **argv)
{
    if ( argc == 1 ) {
        if ( write_case("cell", MAT_COMPRESSION_NONE) ||
             write_case("struct", MAT_COMPRESSION_NONE) )
            return EXIT_FAILURE;
#if HAVE_ZLIB
        if ( write_case("cell", MAT_COMPRESSION_ZLIB) ||
             write_case("struct", MAT_COMPRESSION_ZLIB) )
            return EXIT_FAILURE;
#endif
        return EXIT_SUCCESS;
    }

    if ( argc == 2 && (strcmp(argv[1], "cell") == 0 || strcmp(argv[1], "struct") == 0) )
        return write_case(argv[1], MAT_COMPRESSION_NONE);

    if ( argc == 3 && strcmp(argv[2], "zlib") == 0 &&
         (strcmp(argv[1], "cell") == 0 || strcmp(argv[1], "struct") == 0) ) {
#if HAVE_ZLIB
        return write_case(argv[1], MAT_COMPRESSION_ZLIB);
#else
        fprintf(stderr, "zlib compression is not available\n");
        return EXIT_FAILURE;
#endif
    }

    fprintf(stderr, "Usage: %s [cell|struct [zlib]]\n", argv[0]);
    return EXIT_FAILURE;
}
