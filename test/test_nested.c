/*
 * Regression test for nested cell and struct variables exceeding the
 * maximum nesting depth (issue #350).
 */

#include "matio.h"

#include <stdio.h>
#include <stdlib.h>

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
write_nested(const char *filename, matvar_t *var)
{
    mat_t *mat;
    int err;

    mat = Mat_CreateVer(filename, NULL, MAT_FT_MAT5);
    if ( mat == NULL ) {
        fprintf(stderr, "Could not create %s\n", filename);
        Mat_VarFree(var);
        return EXIT_FAILURE;
    }

    err = Mat_VarWrite(mat, var, MAT_COMPRESSION_NONE);
    Mat_VarFree(var);
    Mat_Close(mat);
    if ( err ) {
        fprintf(stderr, "Could not write %s\n", filename);
        return EXIT_FAILURE;
    }

    return EXIT_SUCCESS;
}

int
main(void)
{
    matvar_t *var;

    var = create_nested_cell();
    if ( var == NULL || write_nested("issue350_nested_cell.mat", var) )
        return EXIT_FAILURE;

    var = create_nested_struct();
    if ( var == NULL || write_nested("issue350_nested_struct.mat", var) )
        return EXIT_FAILURE;

    return EXIT_SUCCESS;
}
