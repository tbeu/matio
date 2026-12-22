/** @file mat73.c
 * Matlab MAT version 7.3 file functions
 * @ingroup MAT
 */
/*
 * Copyright (c) 2015-2026, The matio contributors
 * Copyright (c) 2005-2014, Christopher C. Hulbert
 * All rights reserved.
 *
 * SPDX-License-Identifier: BSD-2-Clause
 */

#include "matio_private.h"
#if defined(MAT73) && MAT73
#include "mat73.h"
#include "mcos.h"
#endif
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <math.h>
#include <time.h>
#include <errno.h>
#if defined(_MSC_VER) || defined(__MINGW32__)
#define strdup _strdup
#endif

#if defined(MAT73) && MAT73
#if HAVE_HDF5

static const char *ClassNames[] = {"",       "cell",   "struct", "object", "char",    "sparse",
                                   "double", "single", "int8",   "uint8",  "int16",   "uint16",
                                   "int32",  "uint32", "int64",  "uint64", "function"};

struct ReadNextIterData
{
    mat_t *mat;
    matvar_t *matvar;
    mat_iter_pred_t pred;
    const void *pred_user_data;
};

struct ReadGroupInfoIterData
{
    hsize_t nfields;
    matvar_t *matvar;
};

#if H5_VERSION_GE(1, 10, 0)
#define H5RDEREFERENCE(obj_id, ref_type, _ref) \
    H5Rdereference2((obj_id), H5P_DATASET_ACCESS_DEFAULT, (ref_type), (_ref))
#else
#define H5RDEREFERENCE(obj_id, ref_type, _ref) H5Rdereference((obj_id), (ref_type), (_ref))
#endif

#if H5_VERSION_GE(1, 12, 0)
#define H5O_INFO_T H5O_info2_t
#define H5OGET_INFO_BY_NAME(loc_id, name, oinfo, lapl_id) \
    H5Oget_info_by_name3((loc_id), (name), (oinfo), H5O_INFO_BASIC, (lapl_id));
#elif H5_VERSION_GE(1, 10, 3)
#define H5O_INFO_T H5O_info_t
#define H5OGET_INFO_BY_NAME(loc_id, name, oinfo, lapl_id) \
    H5Oget_info_by_name2((loc_id), (name), (oinfo), H5O_INFO_BASIC, (lapl_id));
#else
#define H5O_INFO_T H5O_info_t
#define H5OGET_INFO_BY_NAME(loc_id, name, oinfo, lapl_id) \
    H5Oget_info_by_name((loc_id), (name), (oinfo), (lapl_id));
#endif

#if !defined(MAT73_DEFLATE_LEVEL)
/* Deflate level for numeric and logical data, the level MATLAB itself writes */
#define MAT73_DEFLATE_LEVEL 3
#endif

#if !defined(MAX_RANK)
/* Maximal number of dimensions for stack allocated temporary dimension arrays */
#define MAX_RANK (3)
#endif

#if !defined(MAX_CLASS_NAME)
/* Maximal length of the MATLAB_class attribute value */
#define MAX_CLASS_NAME (256)
#endif

/*===========================================================================
 *  Private functions
 *===========================================================================
 */
static enum matio_classes ClassStr2ClassType(const char *name);
static enum matio_classes DataType2ClassType(enum matio_types type);
static hid_t ClassType2H5T(enum matio_classes class_type);
static hid_t DataType2H5T(enum matio_types data_type);
static hid_t SizeType2H5T(void);
static hid_t DataType(hid_t h5_type, int isComplex);
static void Mat_H5GetChunkSize(size_t rank, const hsize_t *dims, hsize_t *chunk_dims);
static int Mat_H5TypeIsComplex(hid_t type_id);
static int Mat_H5ReadScalarAttribute(hid_t attr_id, hid_t mem_type, void *value);
static int Mat_H5ReadVarInfo(matvar_t *matvar, hid_t dset_id);
static size_t *Mat_H5ReadDims(hid_t dset_id, hsize_t *nelems, int *rank);
static int Mat_H5CheckAttributeStorage(hid_t attr_id, H5T_class_t type_class, hsize_t nelems);
static int Mat_H5ReadFieldNames(matvar_t *matvar, hid_t dset_id, hsize_t *nfields);
static int Mat_H5RejectExternalStorage(hid_t dset_id);
static int Mat_H5ReadDatasetInfo(mat_t *mat, matvar_t *matvar, hid_t dset_id);
static int Mat_H5ReadGroupInfo(mat_t *mat, matvar_t *matvar, hid_t dset_id);
static int Mat_H5ReadNextReferenceInfo(hid_t ref_id, matvar_t *matvar, mat_t *mat);
static int Mat_H5ReadNextReferenceData(matvar_t *matvar, mat_t *mat);
static void Mat_H5ReleaseId(matvar_t *matvar);
static int Mat_VarWriteEmpty(hid_t id, matvar_t *matvar, const char *name, const char *class_name);
static int Mat_VarWriteCell73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                              hsize_t *dims);
static int Mat_VarWriteChar73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims);
static int Mat_WriteEmptyVariable73(hid_t id, const char *name, hsize_t rank, size_t *dims);
static int Mat_VarWriteLogical73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims);
static int Mat_VarWriteNumeric73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims,
                                 hsize_t *max_dims);
static int Mat_VarWriteAppendNumeric73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims,
                                       int dim);
static int Mat_VarWriteSparse73(hid_t id, matvar_t *matvar, const char *name);
static int Mat_VarWriteStruct73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                                hsize_t *dims, hsize_t *max_dims);
static int Mat_VarWriteAppendStruct73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                                      hsize_t *dims, int dim);
static int Mat_VarWriteNext73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id);
static int Mat_VarWriteAppendNext73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                                    int dim);
static int Mat_VarWriteNextType73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                                  hsize_t *dims);
static int Mat_VarWriteAppendNextType73(hid_t id, matvar_t *matvar, const char *name,
                                        hid_t *refs_id, hsize_t *dims, int dim);
static herr_t Mat_VarReadNextInfoIterate(hid_t id, const char *name, const H5L_info_t *info,
                                         void *op_data);
static herr_t Mat_H5ReadGroupInfoIterate(hid_t dset_id, const char *name, const H5L_info_t *info,
                                         void *op_data);
static int Mat_H5ReadData(hid_t dset_id, hid_t h5_type, hid_t mem_space, hid_t dset_space,
                          int isComplex, void *data);
static int Mat_H5WriteData(hid_t dset_id, hid_t h5_type, hid_t mem_space, hid_t dset_space,
                           int isComplex, void *data);
static int Mat_H5WriteAppendData(hid_t id, hid_t h5_type, int mrank, const char *name,
                                 const size_t *mdims, hsize_t *dims, int dim, int isComplex,
                                 void *data);
static int Mat_VarWriteRef(hid_t id, matvar_t *matvar, enum matio_compression compression,
                           hid_t *refs_id, hobj_ref_t *ref, hsize_t *num_refs_p);

/** Maximum recursion depth when reading HDF5 references */
#define MAX_REF_DEPTH 32
/** Phase-change threshold: use dense (indexed) link storage from the start */
#define REFS_LINK_PHASE_CHANGE_MAX_COMPACT 0
#define REFS_LINK_PHASE_CHANGE_MIN_DENSE 0
/** Estimated number of entries and average name length in /#refs# group */
#define REFS_EST_NUM_ENTRIES 512
#define REFS_EST_NAME_LEN 6
/** Metadata block allocation size in bytes */
#define META_BLOCK_SIZE 65536

/** @brief Create an HDF5 simple dataspace from matvar dimensions
 *
 * The dimensions are reversed to match the file dataspace.
 */
static hid_t
Mat_dims_to_space(int rank, const size_t *dims)
{
    int i;
    hsize_t *h5dims = (hsize_t *)malloc((size_t)rank * sizeof(hsize_t));
    hid_t space_id;
    if ( NULL == h5dims )
        return H5Screate(H5S_SCALAR);
    for ( i = 0; i < rank; i++ )
        h5dims[i] = (hsize_t)dims[rank - i - 1];
    space_id = H5Screate_simple(rank, h5dims, NULL);
    free(h5dims);
    return space_id;
}

/** @brief Create the /#refs# group with properties optimized for many members */
static hid_t
Mat_CreateRefsGroup(hid_t id)
{
    hid_t gcpl = H5Pcreate(H5P_GROUP_CREATE);
    hid_t refs_id;
    /* Transition to dense (indexed) storage immediately for fast lookup */
    H5Pset_link_phase_change(gcpl, REFS_LINK_PHASE_CHANGE_MAX_COMPACT,
                             REFS_LINK_PHASE_CHANGE_MIN_DENSE);
    /* Hint about expected number of entries and name length */
    H5Pset_est_link_info(gcpl, REFS_EST_NUM_ENTRIES, REFS_EST_NAME_LEN);
    refs_id = H5Gcreate(id, "/#refs#", H5P_DEFAULT, gcpl, H5P_DEFAULT);
    H5Pclose(gcpl);
    return refs_id;
}

static enum matio_classes
ClassStr2ClassType(const char *name)
{
    enum matio_classes id = MAT_C_EMPTY;
    if ( NULL != name ) {
        int k;
        for ( k = 1; k < 17; k++ ) {
            if ( 0 == strcmp(name, ClassNames[k]) ) {
                id = (enum matio_classes)k;
                break;
            }
        }
    }

    return id;
}

static enum matio_classes
DataType2ClassType(enum matio_types type)
{
    switch ( type ) {
        case MAT_T_DOUBLE:
            return MAT_C_DOUBLE;
        case MAT_T_SINGLE:
            return MAT_C_SINGLE;
#ifdef HAVE_MAT_INT64_T
        case MAT_T_INT64:
            return MAT_C_INT64;
#endif
#ifdef HAVE_MAT_UINT64_T
        case MAT_T_UINT64:
            return MAT_C_UINT64;
#endif
        case MAT_T_INT32:
            return MAT_C_INT32;
        case MAT_T_UINT32:
            return MAT_C_UINT32;
        case MAT_T_INT16:
            return MAT_C_INT16;
        case MAT_T_UINT16:
            return MAT_C_UINT16;
        case MAT_T_INT8:
            return MAT_C_INT8;
        case MAT_T_UINT8:
            return MAT_C_UINT8;
        default:
            return MAT_C_EMPTY;
    }
}

static hid_t
ClassType2H5T(enum matio_classes class_type)
{
    switch ( class_type ) {
        case MAT_C_DOUBLE:
            return H5T_NATIVE_DOUBLE;
        case MAT_C_SINGLE:
            return H5T_NATIVE_FLOAT;
        case MAT_C_INT64:
#if CHAR_BIT * SIZEOF_SHORT == 64
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 64
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 64
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 64
            return H5T_NATIVE_LLONG;
#endif
        case MAT_C_UINT64:
#if CHAR_BIT * SIZEOF_SHORT == 64
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 64
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 64
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 64
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_C_INT32:
#if CHAR_BIT == 32
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 32
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 32
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 32
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 32
            return H5T_NATIVE_LLONG;
#endif
        case MAT_C_UINT32:
#if CHAR_BIT == 32
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 32
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 32
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 32
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 32
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_C_INT16:
#if CHAR_BIT == 16
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 16
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 16
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 16
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 16
            return H5T_NATIVE_LLONG;
#endif
        case MAT_C_UINT16:
#if CHAR_BIT == 16
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 16
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 16
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 16
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 16
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_C_INT8:
#if CHAR_BIT == 8
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 8
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 8
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 8
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 8
            return H5T_NATIVE_LLONG;
#endif
        case MAT_C_UINT8:
#if CHAR_BIT == 8
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 8
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 8
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 8
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 8
            return H5T_NATIVE_ULLONG;
#endif
        default:
            return -1;
    }
}

static hid_t
DataType2H5T(enum matio_types data_type)
{
    switch ( data_type ) {
        case MAT_T_DOUBLE:
            return H5T_NATIVE_DOUBLE;
        case MAT_T_SINGLE:
            return H5T_NATIVE_FLOAT;
        case MAT_T_INT64:
#if CHAR_BIT * SIZEOF_SHORT == 64
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 64
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 64
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 64
            return H5T_NATIVE_LLONG;
#endif
        case MAT_T_UINT64:
#if CHAR_BIT * SIZEOF_SHORT == 64
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 64
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 64
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 64
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_T_INT32:
#if CHAR_BIT == 32
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 32
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 32
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 32
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 32
            return H5T_NATIVE_LLONG;
#endif
        case MAT_T_UINT32:
#if CHAR_BIT == 32
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 32
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 32
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 32
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 32
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_T_INT16:
#if CHAR_BIT == 16
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 16
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 16
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 16
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 16
            return H5T_NATIVE_LLONG;
#endif
        case MAT_T_UINT16:
        case MAT_T_UTF16:
#if CHAR_BIT == 16
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 16
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 16
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 16
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 16
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_T_INT8:
#if CHAR_BIT == 8
            return H5T_NATIVE_SCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 8
            return H5T_NATIVE_SHORT;
#elif CHAR_BIT * SIZEOF_INT == 8
            return H5T_NATIVE_INT;
#elif CHAR_BIT * SIZEOF_LONG == 8
            return H5T_NATIVE_LONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 8
            return H5T_NATIVE_LLONG;
#endif
        case MAT_T_UINT8:
#if CHAR_BIT == 8
            return H5T_NATIVE_UCHAR;
#elif CHAR_BIT * SIZEOF_SHORT == 8
            return H5T_NATIVE_USHORT;
#elif CHAR_BIT * SIZEOF_INT == 8
            return H5T_NATIVE_UINT;
#elif CHAR_BIT * SIZEOF_LONG == 8
            return H5T_NATIVE_ULONG;
#elif CHAR_BIT * SIZEOF_LONG_LONG == 8
            return H5T_NATIVE_ULLONG;
#endif
        case MAT_T_UTF8:
            return H5T_NATIVE_CHAR;
        default:
            return -1;
    }
}

static hid_t
SizeType2H5T(void)
{
    if ( sizeof(size_t) == H5Tget_size(H5T_NATIVE_HSIZE) )
        return H5T_NATIVE_HSIZE;
    else if ( sizeof(size_t) == H5Tget_size(H5T_NATIVE_ULLONG) )
        return H5T_NATIVE_ULLONG;
    else if ( sizeof(size_t) == H5Tget_size(H5T_NATIVE_ULONG) )
        return H5T_NATIVE_ULONG;
    else if ( sizeof(size_t) == H5Tget_size(H5T_NATIVE_UINT) )
        return H5T_NATIVE_UINT;
    else if ( sizeof(size_t) == H5Tget_size(H5T_NATIVE_USHORT) )
        return H5T_NATIVE_USHORT;
    else
        return -1;
}

static hid_t
DataType(hid_t h5_type, int isComplex)
{
    hid_t h5_dtype;
    if ( isComplex ) {
        size_t h5_size = H5Tget_size(h5_type);
        h5_dtype = H5Tcreate(H5T_COMPOUND, 2 * h5_size);
        H5Tinsert(h5_dtype, "real", 0, h5_type);
        H5Tinsert(h5_dtype, "imag", h5_size, h5_type);
    } else {
        h5_dtype = H5Tcopy(h5_type);
    }
    return h5_dtype;
}

static void
Mat_H5GetChunkSize(size_t rank, const hsize_t *dims, hsize_t *chunk_dims)
{
    hsize_t i, j, chunk_size = 1;

    for ( i = 0; i < rank; i++ ) {
        chunk_dims[i] = 1;
        for ( j = 4096 / chunk_size; j > 1; j >>= 1 ) {
            if ( dims[i] >= j ) {
                chunk_dims[i] = j;
                break;
            }
        }
        chunk_size *= chunk_dims[i];
    }
}

static int
Mat_H5TypeIsComplex(hid_t type_id)
{
    hid_t member0_type;
    hid_t member1_type;
    size_t member_size;
    int nmembers;
    int is_complex;

    if ( H5T_COMPOUND != H5Tget_class(type_id) ) {
        return 0;
    }

    nmembers = H5Tget_nmembers(type_id);
    if ( 2 != nmembers ) {
        return 0;
    }

    member0_type = H5Tget_member_type(type_id, 0);
    member1_type = H5Tget_member_type(type_id, 1);
    if ( member0_type < 0 || member1_type < 0 ) {
        if ( member0_type >= 0 )
            H5Tclose(member0_type);
        if ( member1_type >= 0 )
            H5Tclose(member1_type);
        return 0;
    }

    member_size = H5Tget_size(member0_type);
    is_complex = (H5Tequal(member0_type, member1_type) > 0) &&
                 (0 == H5Tget_member_offset(type_id, 0)) &&
                 (member_size == H5Tget_member_offset(type_id, 1)) &&
                 (2 * member_size == H5Tget_size(type_id));

    H5Tclose(member0_type);
    H5Tclose(member1_type);

    return is_complex;
}

static int
Mat_H5ReadScalarAttribute(hid_t attr_id, hid_t mem_type, void *value)
{
    H5S_class_t attr_class;
    hid_t space_id;
    herr_t herr;
    hssize_t npoints;

    space_id = H5Aget_space(attr_id);
    if ( space_id < 0 ) {
        return MATIO_E_FAIL_TO_IDENTIFY;
    }

    attr_class = H5Sget_simple_extent_type(space_id);
    npoints = H5Sget_simple_extent_npoints(space_id);
    H5Sclose(space_id);

    if ( ((H5S_SCALAR != attr_class) && (H5S_SIMPLE != attr_class)) || 1 != npoints ) {
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }

    herr = H5Aread(attr_id, mem_type, value);
    if ( herr < 0 ) {
        return MATIO_E_GENERIC_READ_ERROR;
    }

    return MATIO_E_NO_ERROR;
}

static int
Mat_H5ReadVarInfo(matvar_t *matvar, hid_t dset_id)
{
    hid_t attr_id, type_id, mem_type_id = H5I_INVALID_HID;
    int err = MATIO_E_NO_ERROR;
    char *class_str;
    size_t class_len;

    matvar->internal->id = dset_id;
    attr_id = H5Aopen_by_name(dset_id, ".", "MATLAB_class", H5P_DEFAULT, H5P_DEFAULT);
    if ( attr_id < 1 ) {
        H5Aclose(attr_id);
        return MATIO_E_FAIL_TO_IDENTIFY;
    }
    type_id = H5Aget_type(attr_id);
    if ( type_id == H5I_INVALID_HID ) {
        H5Tclose(type_id);
        H5Aclose(attr_id);
        return MATIO_E_FAIL_TO_IDENTIFY;
    }
    class_len = H5Tget_size(type_id);
    /* The MATLAB_class attribute must be a scalar fixed-length string of
     * bounded size. The scalar/extent guard lives in Mat_H5ReadScalarAttribute;
     * here we additionally reject variable-length strings and enforce a maximum
     * length so that class_len + 1 cannot wrap on 32-bit platforms. H5Tget_size
     * on a variable-length string returns sizeof(char *), which would otherwise
     * truncate the class name.
     */
    if ( H5T_STRING != H5Tget_class(type_id) || 0 < H5Tis_variable_str(type_id) ) {
        H5Tclose(type_id);
        H5Aclose(attr_id);
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    if ( 0 == class_len || class_len > MAX_CLASS_NAME ) {
        H5Tclose(type_id);
        H5Aclose(attr_id);
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    mem_type_id = H5Tcopy(H5T_C_S1);
    if ( mem_type_id == H5I_INVALID_HID ) {
        H5Tclose(type_id);
        H5Aclose(attr_id);
        return MATIO_E_FAIL_TO_IDENTIFY;
    }
    if ( 0 > H5Tset_size(mem_type_id, class_len + 1) ||
         0 > H5Tset_strpad(mem_type_id, H5T_STR_NULLTERM) ) {
        H5Tclose(mem_type_id);
        H5Tclose(type_id);
        H5Aclose(attr_id);
        return MATIO_E_FAIL_TO_IDENTIFY;
    }
    class_str = (char *)calloc(class_len + 1, 1);
    if ( NULL != class_str ) {
        err = Mat_H5ReadScalarAttribute(attr_id, mem_type_id, class_str);
        if ( err ) {
            free(class_str);
            H5Tclose(mem_type_id);
            H5Tclose(type_id);
            H5Aclose(attr_id);
            return err;
        }
        class_str[class_len] = '\0';
        matvar->class_type = ClassStr2ClassType(class_str);
        if ( MAT_C_EMPTY == matvar->class_type ) {
            /* Check for MCOS object: unknown class name on a dataset.
             * MCOS objects in v7.3 are stored as uint8 datasets with a
             * non-standard MATLAB_class attribute. Groups with unknown class
             * names (e.g. enumeration types) are not MCOS objects but
             * struct-like containers (read as MAT_C_STRUCT).
             */
#if defined(MCOS) && MCOS
            if ( H5Iget_type(dset_id) == H5I_DATASET && 0 != strcmp(class_str, "logical") &&
                 0 != strcmp(class_str, "unknown") && 0 != strcmp(class_str, "canonical empty") ) {
                /* Likely an MCOS object - store class name and mark as opaque */
                matvar->class_type = MAT_C_OPAQUE;
                matvar->internal->class_name = strdup(class_str);
                matvar->internal->type_name = strdup("MCOS");
                if ( NULL == matvar->internal->class_name || NULL == matvar->internal->type_name ) {
                    free(class_str);
                    H5Tclose(mem_type_id);
                    H5Tclose(type_id);
                    H5Aclose(attr_id);
                    return MATIO_E_OUT_OF_MEMORY;
                }
                matvar->data_type = MAT_T_UINT8;
            } else if ( H5Iget_type(dset_id) == H5I_GROUP && 0 != strcmp(class_str, "logical") &&
                        0 != strcmp(class_str, "unknown") ) {
                /* Group with unknown class (e.g. enum instance) - treat as struct */
                matvar->class_type = MAT_C_STRUCT;
            }
#endif
        }
        if ( MAT_C_EMPTY == matvar->class_type || MAT_C_CHAR == matvar->class_type ) {
            int int_decode = 0;
            if ( H5Aexists_by_name(dset_id, ".", "MATLAB_int_decode", H5P_DEFAULT) ) {
                hid_t attr_id2 =
                    H5Aopen_by_name(dset_id, ".", "MATLAB_int_decode", H5P_DEFAULT, H5P_DEFAULT);
                err = Mat_H5ReadScalarAttribute(attr_id2, H5T_NATIVE_INT, &int_decode);
                H5Aclose(attr_id2);
                if ( err ) {
                    free(class_str);
                    H5Tclose(mem_type_id);
                    H5Tclose(type_id);
                    H5Aclose(attr_id);
                    return err;
                }
            }
            switch ( int_decode ) {
                case 2:
                    matvar->data_type = MAT_T_UINT16;
                    break;
                case 1:
                    matvar->data_type = MAT_T_UINT8;
                    break;
                case 4:
                    matvar->data_type = MAT_T_UINT32;
                    break;
                default:
                    matvar->data_type = MAT_T_UNKNOWN;
                    break;
            }
            if ( MAT_C_EMPTY == matvar->class_type ) {
                /* Check if this is a logical variable */
                if ( 0 == strcmp(class_str, "logical") ) {
                    matvar->isLogical = MAT_F_LOGICAL;
                }
                matvar->class_type = DataType2ClassType(matvar->data_type);
            } else if ( MAT_T_UNKNOWN == matvar->data_type ) {
                matvar->data_type = MAT_T_UINT16;
            }
        } else {
            matvar->data_type = ClassType2DataType(matvar->class_type);
        }
        free(class_str);
    } else {
        err = MATIO_E_OUT_OF_MEMORY;
    }
    H5Tclose(mem_type_id);
    H5Tclose(type_id);
    H5Aclose(attr_id);

    if ( err ) {
        return err;
    }

    /* Check if the variable is global */
    if ( H5Aexists_by_name(dset_id, ".", "MATLAB_global", H5P_DEFAULT) ) {
        attr_id = H5Aopen_by_name(dset_id, ".", "MATLAB_global", H5P_DEFAULT, H5P_DEFAULT);
        err = Mat_H5ReadScalarAttribute(attr_id, H5T_NATIVE_INT, &matvar->isGlobal);
        H5Aclose(attr_id);
        if ( err ) {
            return err;
        }
    }

    return MATIO_E_NO_ERROR;
}

static size_t *
Mat_H5ReadDims(hid_t dset_id, hsize_t *nelems, int *rank)
{
    hid_t space_id;
    size_t *perm_dims;

    *nelems = 0;
    space_id = H5Dget_space(dset_id);
    *rank = H5Sget_simple_extent_ndims(space_id);
    if ( 0 > *rank ) {
        *rank = 0;
        H5Sclose(space_id);
        return NULL;
    }
    if ( 0 == *rank ) {
        /* Scalar (rank-0) dataspace. A malloc(0) here hands the callers that
         * read dims[0] (empty-array and sparse ir/jc/data readers) a
         * zero-length buffer, so they read out of bounds. Return one zeroed
         * element instead; rank stays 0 so callers that special-case a scalar
         * still do, and those reading dims[0] see a defined value. */
        perm_dims = (size_t *)calloc(1, sizeof(*perm_dims));
        H5Sclose(space_id);
        if ( NULL != perm_dims ) {
            *nelems = 1;
        } else {
            Mat_Critical("Error allocating memory for matvar->dims");
        }
        return perm_dims;
    }
    perm_dims = (size_t *)malloc(*rank * sizeof(*perm_dims));
    if ( NULL != perm_dims ) {
        int err = 0;
        if ( MAX_RANK >= *rank ) {
            hsize_t dims[MAX_RANK];
            int k;
            size_t tmp = 1;
            herr_t herr = H5Sget_simple_extent_dims(space_id, dims, NULL);
            if ( herr >= 0 ) {
                /* Permute dimensions */
                for ( k = 0; k < *rank; k++ ) {
                    perm_dims[k] = (size_t)dims[*rank - k - 1];
                    err |= Mul(&tmp, tmp, perm_dims[k]);
                }
                if ( err ) {
                    free(perm_dims);
                    perm_dims = NULL;
                    *rank = 0;
                    Mat_Critical("Integer multiplication overflow");
                }
                *nelems = (hsize_t)tmp;
            } else {
                *nelems = 0;
                *rank = 0;
                free(perm_dims);
                perm_dims = NULL;
                Mat_Critical("H5Sget_simple_extent_dims failed");
            }
            H5Sclose(space_id);
        } else {
            hsize_t *dims = (hsize_t *)malloc(*rank * sizeof(hsize_t));
            if ( NULL != dims ) {
                int k;
                size_t tmp = 1;
                herr_t herr = H5Sget_simple_extent_dims(space_id, dims, NULL);
                if ( herr >= 0 ) {
                    /* Permute dimensions */
                    for ( k = 0; k < *rank; k++ ) {
                        perm_dims[k] = (size_t)dims[*rank - k - 1];
                        err |= Mul(&tmp, tmp, perm_dims[k]);
                    }
                    if ( err ) {
                        free(perm_dims);
                        perm_dims = NULL;
                        *rank = 0;
                        Mat_Critical("Integer multiplication overflow");
                    }
                    *nelems = (hsize_t)tmp;
                } else {
                    *nelems = 0;
                    *rank = 0;
                    free(perm_dims);
                    perm_dims = NULL;
                    Mat_Critical("H5Sget_simple_extent_dims failed");
                }
                free(dims);
                H5Sclose(space_id);
            } else {
                free(perm_dims);
                perm_dims = NULL;
                *rank = 0;
                H5Sclose(space_id);
                Mat_Critical("Error allocating memory for dims");
            }
        }
    } else {
        *rank = 0;
        H5Sclose(space_id);
        Mat_Critical("Error allocating memory for matvar->dims");
    }

    return perm_dims;
}

/** @brief Check that an attribute stores all the data that H5Aread copies
 *
 * HDF5 keeps the data of an attribute with the datatype size from the file,
 * but H5Aread copies object references and variable-length data with the size
 * they take in the file, which depends on the size of addresses in the file.
 * In a crafted file the stored data can be smaller than what is copied.
 * H5Aget_type reports the size in memory and cannot tell.
 *
 * @ingroup mat_internal
 * @param attr_id HDF5 attribute identifier
 * @param type_class H5T_REFERENCE (object reference) or H5T_VLEN
 * @param nelems Number of elements to read
 * @retval 0 on success
 */
static int
Mat_H5CheckAttributeStorage(hid_t attr_id, H5T_class_t type_class, hsize_t nelems)
{
    hid_t file_id, fcpl_id;
    herr_t herr = -1;
    size_t sizeof_addr = 0, elem_size;

    file_id = H5Iget_file_id(attr_id);
    if ( 0 > file_id )
        return MATIO_E_GENERIC_READ_ERROR;
    fcpl_id = H5Fget_create_plist(file_id);
    H5Fclose(file_id);
    if ( 0 <= fcpl_id ) {
        herr = H5Pget_sizes(fcpl_id, &sizeof_addr, NULL);
        H5Pclose(fcpl_id);
    }
    if ( 0 > herr || 0 == sizeof_addr )
        return MATIO_E_GENERIC_READ_ERROR;

    /* An object reference is an address, a variable-length element is the
     * length (4 bytes) and a global heap ID (an address and a 4-byte index) */
    elem_size = H5T_REFERENCE == type_class ? sizeof_addr : 4 + sizeof_addr + 4;
    if ( H5Aget_storage_size(attr_id) / elem_size < nelems )
        return MATIO_E_FILE_FORMAT_VIOLATION;

    return MATIO_E_NO_ERROR;
}

static int
Mat_H5ReadFieldNames(matvar_t *matvar, hid_t dset_id, hsize_t *nfields)
{
    hsize_t i;
    hid_t attr_id, space_id, names_id = H5I_INVALID_HID;
    herr_t herr;
    int err = MATIO_E_NO_ERROR, ndims;

    *nfields = 0;
    attr_id = H5Aopen_by_name(dset_id, ".", "MATLAB_fields", H5P_DEFAULT, H5P_DEFAULT);
    if ( attr_id < 1 ) {
        H5Aclose(attr_id);
        return MATIO_E_FAIL_TO_IDENTIFY;
    }
    /* Long field name lists are stored in a dataset that MATLAB_fields refers to */
    {
        hobj_ref_t ref;
        H5O_type_t obj_type;
        hid_t ref_type_id = H5Aget_type(attr_id);
        const size_t ref_size = H5Tget_size(ref_type_id);
        if ( H5T_REFERENCE == H5Tget_class(ref_type_id) ) {
            if ( ref_size != H5Tget_size(H5T_STD_REF_OBJ) )
                err = MATIO_E_FILE_FORMAT_VIOLATION;
            else
                err = Mat_H5CheckAttributeStorage(attr_id, H5T_REFERENCE, 1);
            if ( MATIO_E_NO_ERROR == err &&
                 MATIO_E_NO_ERROR == Mat_H5ReadScalarAttribute(attr_id, H5T_STD_REF_OBJ, &ref) &&
                 H5Rget_obj_type2(dset_id, H5R_OBJECT, &ref, &obj_type) >= 0 &&
                 H5O_TYPE_DATASET == obj_type )
                names_id = H5RDEREFERENCE(dset_id, H5R_OBJECT, &ref);
        }
        H5Tclose(ref_type_id);
        if ( err ) {
            H5Aclose(attr_id);
            return err;
        }
    }
    space_id = names_id >= 0 ? H5Dget_space(names_id) : H5Aget_space(attr_id);
    if ( space_id == H5I_INVALID_HID ) {
        H5Sclose(space_id);
        if ( names_id >= 0 )
            H5Dclose(names_id);
        H5Aclose(attr_id);
        return MATIO_E_GENERIC_READ_ERROR;
    }
    ndims = H5Sget_simple_extent_ndims(space_id);
    if ( 0 > ndims || 1 < ndims ) {
        *nfields = 0;
        H5Sclose(space_id);
        if ( names_id >= 0 )
            H5Dclose(names_id);
        H5Aclose(attr_id);
        return MATIO_E_GENERIC_READ_ERROR;
    }
    if ( H5Sget_simple_extent_dims(space_id, nfields, NULL) < 0 ) {
        *nfields = 0;
    }
    matvar->internal->num_fields = 0;
    if ( *nfields > 0 ) {
        hid_t type_id, super_id;
        H5T_class_t type_class, super_class;
        hvl_t *fieldnames_vl = (hvl_t *)calloc((size_t)(*nfields), sizeof(*fieldnames_vl));
        if ( fieldnames_vl == NULL ) {
            H5Sclose(space_id);
            if ( names_id >= 0 )
                H5Dclose(names_id);
            H5Aclose(attr_id);
            return MATIO_E_OUT_OF_MEMORY;
        }
        type_id = names_id >= 0 ? H5Dget_type(names_id) : H5Aget_type(attr_id);
        if ( type_id == H5I_INVALID_HID ) {
            H5Tclose(type_id);
            free(fieldnames_vl);
            H5Sclose(space_id);
            if ( names_id >= 0 )
                H5Dclose(names_id);
            H5Aclose(attr_id);
            return MATIO_E_GENERIC_READ_ERROR;
        }
        type_class = H5Tget_class(type_id);
        if ( type_class != H5T_VLEN ) {
            H5Tclose(type_id);
            free(fieldnames_vl);
            H5Sclose(space_id);
            if ( names_id >= 0 )
                H5Dclose(names_id);
            H5Aclose(attr_id);
            return MATIO_E_GENERIC_READ_ERROR;
        }
        super_id = H5Tget_super(type_id);
        super_class = H5Tget_class(super_id);
        H5Tclose(super_id);
        if ( super_class != H5T_STRING ) {
            H5Tclose(type_id);
            free(fieldnames_vl);
            H5Sclose(space_id);
            if ( names_id >= 0 )
                H5Dclose(names_id);
            H5Aclose(attr_id);
            return MATIO_E_GENERIC_READ_ERROR;
        }
        if ( MATIO_E_NO_ERROR != (names_id < 0
                                      ? Mat_H5CheckAttributeStorage(attr_id, H5T_VLEN, *nfields)
                                      : Mat_H5RejectExternalStorage(names_id)) ) {
            H5Tclose(type_id);
            free(fieldnames_vl);
            H5Sclose(space_id);
            if ( names_id >= 0 )
                H5Dclose(names_id);
            H5Aclose(attr_id);
            return MATIO_E_FILE_FORMAT_VIOLATION;
        }
        if ( names_id >= 0 )
            herr = H5Dread(names_id, type_id, H5S_ALL, H5S_ALL, H5P_DEFAULT, fieldnames_vl);
        else
            herr = H5Aread(attr_id, type_id, fieldnames_vl);
        if ( herr >= 0 ) {
            matvar->internal->fieldnames =
                (char **)calloc((size_t)(*nfields), sizeof(*matvar->internal->fieldnames));
            if ( matvar->internal->fieldnames != NULL ) {
                for ( i = 0; i < *nfields; i++ ) {
                    matvar->internal->fieldnames[i] = (char *)calloc(fieldnames_vl[i].len + 1, 1);
                    if ( matvar->internal->fieldnames[i] != NULL ) {
                        if ( fieldnames_vl[i].p != NULL ) {
                            memcpy(matvar->internal->fieldnames[i], fieldnames_vl[i].p,
                                   fieldnames_vl[i].len);
                        }
                    } else {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                }
            } else {
                err = MATIO_E_OUT_OF_MEMORY;
            }
            if ( !err )
                matvar->internal->num_fields = (unsigned int)*nfields;
#if H5_VERSION_GE(1, 12, 0)
            H5Treclaim(type_id, space_id, H5P_DEFAULT, fieldnames_vl);
#else
            H5Dvlen_reclaim(type_id, space_id, H5P_DEFAULT, fieldnames_vl);
#endif
            free(fieldnames_vl);
            H5Tclose(type_id);
        } else {
            free(fieldnames_vl);
            H5Tclose(type_id);
            err = MATIO_E_GENERIC_READ_ERROR;
        }
    }

    H5Sclose(space_id);
    if ( names_id >= 0 )
        H5Dclose(names_id);
    H5Aclose(attr_id);

    return err;
}

/** @brief Check that a link leads to an object of the MAT file itself
 *
 * Soft links, external links and user-defined links can resolve to objects
 * in other files, e.g., to an arbitrary local file or to a UNC path. Honoring
 * them when parsing untrusted MAT 7.3 (HDF5) files is an arbitrary-file-read
 * primitive, so only hard links are followed. The link name must be a single
 * path component, optionally with a leading '/' for the root group, so that no
 * other link is traversed on the way.
 *
 * @param loc_id HDF5 file or group identifier
 * @param name Name of the link
 * @retval 1 if the link is a hard link
 * @retval 0 if there is no link of this name
 * @retval -1 if it is any other link or if the name is not a single component
 */
int
Mat_H5CheckHardLink(hid_t loc_id, const char *name)
{
    const char *base;
    htri_t exists;
    H5L_info_t link_info;

    if ( NULL == name )
        return -1;
    base = '/' == name[0] ? name + 1 : name;
    if ( '\0' == base[0] || NULL != strchr(base, '/') || 0 == strcmp(base, ".") )
        return -1;
    exists = H5Lexists(loc_id, name, H5P_DEFAULT);
    if ( 0 == exists )
        return 0;
    if ( 0 > exists || 0 > H5Lget_info(loc_id, name, &link_info, H5P_DEFAULT) )
        return -1;
    if ( H5L_TYPE_HARD != link_info.type ) {
        Mat_Critical("Soft, external or user-defined links are not permitted: %s", name);
        return -1;
    }
    return 1;
}

/* The datasets of a sparse array are opened by name */
static int
Mat_H5CheckSparseLinks(hid_t dset_id)
{
    if ( 0 > Mat_H5CheckHardLink(dset_id, "ir") || 0 > Mat_H5CheckHardLink(dset_id, "jc") ||
         0 > Mat_H5CheckHardLink(dset_id, "data") )
        return MATIO_E_FILE_FORMAT_VIOLATION;
    return MATIO_E_NO_ERROR;
}

/** @brief Reject datasets that rely on external storage or virtual datasets
 *
 * External-storage (H5Pset_external) and virtual (H5D_VIRTUAL) datasets
 * service reads from files other than the MAT file itself. Honoring them when
 * parsing untrusted MAT 7.3 (HDF5) files is an arbitrary-file-read primitive,
 * so they are rejected on the read path.
 *
 * @param dset_id HDF5 dataset identifier
 * @retval MATIO_E_NO_ERROR if the dataset is self-contained
 * @retval MATIO_E_FILE_FORMAT_VIOLATION otherwise
 */
static int
Mat_H5RejectExternalStorage(hid_t dset_id)
{
    if ( H5Iget_type(dset_id) == H5I_DATASET ) {
        hid_t dcpl_id = H5Dget_create_plist(dset_id);
        if ( dcpl_id >= 0 ) {
            H5D_layout_t layout = H5Pget_layout(dcpl_id);
            int n_external = H5Pget_external_count(dcpl_id);
            H5Pclose(dcpl_id);
#if H5_VERSION_GE(1, 10, 0)
            if ( layout == H5D_VIRTUAL || n_external > 0 )
#else
            if ( n_external > 0 )
#endif
            {
                Mat_Critical("External storage / virtual datasets are not permitted");
                return MATIO_E_FILE_FORMAT_VIOLATION;
            }
        }
    }
    return MATIO_E_NO_ERROR;
}

static int
Mat_H5ReadDatasetInfo(mat_t *mat, matvar_t *matvar, hid_t dset_id)
{
    int err;
    hsize_t nelems;

    err = Mat_H5ReadVarInfo(matvar, dset_id);
    if ( err ) {
        return err;
    }

    err = Mat_H5RejectExternalStorage(dset_id);
    if ( err ) {
        return err;
    }

    /* Validate the dataset's storage: check for corrupted chunked datasets */
    {
        hid_t dcpl_id = H5Dget_create_plist(dset_id);
        if ( dcpl_id >= 0 ) {
            H5D_layout_t layout = H5Pget_layout(dcpl_id);
            H5Pclose(dcpl_id);
            if ( layout == H5D_CHUNKED ) {
                H5D_space_status_t space_status;
                if ( H5Dget_space_status(dset_id, &space_status) < 0 ) {
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
            }
        }
    }

    matvar->dims = Mat_H5ReadDims(dset_id, &nelems, &matvar->rank);
    if ( NULL == matvar->dims ) {
        return MATIO_E_UNKNOWN_ERROR;
    }

    /* Check for attribute that indicates an empty array */
    if ( H5Aexists_by_name(dset_id, ".", "MATLAB_empty", H5P_DEFAULT) ) {
        int empty = 0;
        hid_t attr_id = H5Aopen_by_name(dset_id, ".", "MATLAB_empty", H5P_DEFAULT, H5P_DEFAULT);
        err = Mat_H5ReadScalarAttribute(attr_id, H5T_NATIVE_INT, &empty);
        H5Aclose(attr_id);
        if ( err ) {
            return err;
        } else if ( empty ) {
            herr_t herr;
            matvar->rank = (int)matvar->dims[0];
            free(matvar->dims);
            matvar->dims = (size_t *)calloc(matvar->rank, sizeof(*matvar->dims));
            if ( matvar->dims == NULL ) {
                err = MATIO_E_OUT_OF_MEMORY;
            } else {
                hsize_t hrank = (hsize_t)matvar->rank;
                hid_t mem_space_id = H5Screate_simple(1, &hrank, NULL);
                herr = H5Dread(dset_id, SizeType2H5T(), mem_space_id, H5S_ALL, H5P_DEFAULT,
                               matvar->dims);
                H5Sclose(mem_space_id);

                if ( herr < 0 ) {
                    err = MATIO_E_GENERIC_READ_ERROR;
                } else {
                    size_t tmp = 1;
                    err = Mat_MulDims(matvar, &tmp);
                    nelems = (hsize_t)tmp;
                }
            }
        }
        if ( err ) {
            return err;
        }
    }

    /* Test if dataset type is compound and if so if it's complex */
    {
        hid_t type_id = H5Dget_type(dset_id);
        if ( Mat_H5TypeIsComplex(type_id) ) {
            matvar->isComplex = MAT_F_COMPLEX;
        }
        H5Tclose(type_id);
    }

    /* Test if dataset is deflated */
    {
        hid_t plist_id = H5Dget_create_plist(dset_id);
        if ( plist_id > 0 ) {
            const int nFilters = H5Pget_nfilters(plist_id);
            int i;
            for ( i = 0; i < nFilters; i++ ) {
                const H5Z_filter_t filterType =
                    H5Pget_filter2(plist_id, i, NULL, NULL, 0, 0, NULL, NULL);
                if ( H5Z_FILTER_DEFLATE == filterType ) {
                    matvar->compression = MAT_COMPRESSION_ZLIB;
                    break;
                }
            }
            H5Pclose(plist_id);
        }
    }

    /* If the dataset is a cell array read the info of the cells */
    if ( MAT_C_CELL == matvar->class_type ) {
        matvar_t **cells;

        matvar->data_size = sizeof(matvar_t **);
        err = Mul(&matvar->nbytes, nelems, matvar->data_size);
        if ( err ) {
            Mat_Critical("Integer multiplication overflow");
            return err;
        }
        matvar->data = calloc(matvar->nbytes, 1);
        if ( NULL == matvar->data ) {
            Mat_Critical("Couldn't allocate memory for the data");
            return MATIO_E_OUT_OF_MEMORY;
        }
        cells = (matvar_t **)matvar->data;

        if ( nelems ) {
            hobj_ref_t *ref_ids = (hobj_ref_t *)calloc(nelems, sizeof(*ref_ids));
            if ( ref_ids != NULL ) {
                size_t i;
                hid_t mem_space_id = H5Screate_simple(1, &nelems, NULL);
                herr_t herr =
                    H5Dread(dset_id, H5T_STD_REF_OBJ, mem_space_id, H5S_ALL, H5P_DEFAULT, ref_ids);
                H5Sclose(mem_space_id);
                if ( herr < 0 ) {
                    free(ref_ids);
                    return MATIO_E_GENERIC_READ_ERROR;
                }
                for ( i = 0; i < nelems; i++ ) {
                    hid_t ref_id;
                    if ( matvar->internal->hdf5_ref == ref_ids[i] ) {
                        err = MATIO_E_GENERIC_READ_ERROR;
                        break;
                    }
                    cells[i] = Mat_VarCalloc();
                    cells[i]->internal->hdf5_ref = ref_ids[i];
                    /* Closing of ref_id is done in Mat_H5ReadNextReferenceInfo */
                    ref_id = H5RDEREFERENCE(dset_id, H5R_OBJECT, ref_ids + i);
                    if ( ref_id < 0 ) {
                        err = MATIO_E_GENERIC_READ_ERROR;
                    } else {
                        cells[i]->internal->id = ref_id;
                        err = Mat_H5ReadNextReferenceInfo(ref_id, cells[i], mat);
                    }
                    if ( err ) {
                        break;
                    }
                }
                free(ref_ids);
            } else {
                err = MATIO_E_OUT_OF_MEMORY;
            }
        }
    } else if ( MAT_C_STRUCT == matvar->class_type ) {
        /* Empty structures can be a dataset */

        /* Check if the structure defines its fields in MATLAB_fields */
        if ( H5Aexists_by_name(dset_id, ".", "MATLAB_fields", H5P_DEFAULT) ) {
            hsize_t nfields;
            err = Mat_H5ReadFieldNames(matvar, dset_id, &nfields);
        }
    }

    return err;
}

static int
Mat_H5ReadGroupInfo(mat_t *mat, matvar_t *matvar, hid_t dset_id)
{
    int fields_are_variables = 1;
    hsize_t nfields = 0, nelems;
    hid_t attr_id, field_id;
    matvar_t **fields;
    H5O_type_t obj_type;
    int err;

    if ( mat->ref_depth >= MAX_REF_DEPTH ) {
        Mat_Critical("Exceeded maximum reference recursion depth");
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    mat->ref_depth++;

    err = Mat_H5ReadVarInfo(matvar, dset_id);
    if ( err ) {
        goto done_group;
    }

    /* Check if the variable is sparse */
    if ( H5Aexists_by_name(dset_id, ".", "MATLAB_sparse", H5P_DEFAULT) ) {
        hid_t sparse_dset_id;
        unsigned nrows = 0;

        attr_id = H5Aopen_by_name(dset_id, ".", "MATLAB_sparse", H5P_DEFAULT, H5P_DEFAULT);
        err = Mat_H5ReadScalarAttribute(attr_id, H5T_NATIVE_UINT, &nrows);
        H5Aclose(attr_id);
        if ( err ) {
            goto done_group;
        }

        matvar->class_type = MAT_C_SPARSE;

        err = Mat_H5CheckSparseLinks(dset_id);
        if ( err ) {
            goto done_group;
        }

        sparse_dset_id = H5Dopen(dset_id, "jc", H5P_DEFAULT);
        if ( sparse_dset_id < 0 ) {
            err = MATIO_E_GENERIC_READ_ERROR;
            goto done_group;
        }
        matvar->dims = Mat_H5ReadDims(sparse_dset_id, &nelems, &matvar->rank);
        H5Dclose(sparse_dset_id);
        if ( NULL != matvar->dims ) {
            if ( 1 == matvar->rank ) {
                size_t *dims = (size_t *)realloc(matvar->dims, 2 * sizeof(*matvar->dims));
                if ( NULL != dims ) {
                    matvar->rank = 2;
                    matvar->dims = dims;
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                    goto done_group;
                }
            }
            if ( 2 == matvar->rank ) {
                matvar->dims[1] = matvar->dims[0] - 1;
                matvar->dims[0] = nrows;
            }
        } else {
            err = MATIO_E_UNKNOWN_ERROR;
            goto done_group;
        }

        /* Test if dataset type is compound and if so if it's complex */
        if ( H5Lexists(dset_id, "data", H5P_DEFAULT) ) {
            hid_t type_id;
            sparse_dset_id = H5Dopen(dset_id, "data", H5P_DEFAULT);
            if ( sparse_dset_id < 0 ) {
                goto done_group;
            }
            type_id = H5Dget_type(sparse_dset_id);
            if ( Mat_H5TypeIsComplex(type_id) ) {
                matvar->isComplex = MAT_F_COMPLEX;
            }
            H5Tclose(type_id);
            H5Dclose(sparse_dset_id);
        }
        err = MATIO_E_NO_ERROR;
        goto done_group;
    }

    if ( MAT_C_STRUCT != matvar->class_type ) {
        err = MATIO_E_GENERIC_READ_ERROR;
        goto done_group;
    }

    /* Check if the structure defines its fields in MATLAB_fields */
    if ( H5Aexists_by_name(dset_id, ".", "MATLAB_fields", H5P_DEFAULT) ) {
        hsize_t k;
        err = Mat_H5ReadFieldNames(matvar, dset_id, &nfields);
        if ( err ) {
            goto done_group;
        }
        /* The fields are resolved by name: follow only hard links */
        for ( k = 0; k < nfields; k++ ) {
            if ( 0 > Mat_H5CheckHardLink(dset_id, matvar->internal->fieldnames[k]) ) {
                err = MATIO_E_FILE_FORMAT_VIOLATION;
                goto done_group;
            }
        }
    } else {
        herr_t herr;
        H5G_info_t group_info;
        matvar->internal->num_fields = 0;
        group_info.nlinks = 0;
        herr = H5Gget_info(dset_id, &group_info);
        if ( herr >= 0 && group_info.nlinks > 0 ) {
            struct ReadGroupInfoIterData group_data = {0, NULL};

            /* First iteration to retrieve number of relevant links */
            herr = H5Literate(dset_id, H5_INDEX_NAME, H5_ITER_NATIVE, NULL,
                              Mat_H5ReadGroupInfoIterate, (void *)&group_data);
            /* H5Literate returns 0 on full success; >0 only if callback short-circuits */
            if ( herr >= 0 && group_data.nfields > 0 ) {
                matvar->internal->fieldnames = (char **)calloc(
                    (size_t)(group_data.nfields), sizeof(*matvar->internal->fieldnames));
                group_data.nfields = 0;
                group_data.matvar = matvar;
                if ( matvar->internal->fieldnames != NULL ) {
                    /* Second iteration to fill fieldnames */
                    H5Literate(dset_id, H5_INDEX_NAME, H5_ITER_NATIVE, NULL,
                               Mat_H5ReadGroupInfoIterate, (void *)&group_data);
                }
                matvar->internal->num_fields = (unsigned)group_data.nfields;
                nfields = group_data.nfields;
            }
        }
    }

    if ( nfields > 0 ) {
        herr_t herr;
        H5O_INFO_T object_info;
        object_info.type = H5O_TYPE_UNKNOWN;
        herr = H5OGET_INFO_BY_NAME(dset_id, matvar->internal->fieldnames[0], &object_info,
                                   H5P_DEFAULT);
        if ( herr < 0 ) {
            err = MATIO_E_GENERIC_READ_ERROR;
            goto done_group;
        }
        obj_type = object_info.type;
    } else {
        obj_type = H5O_TYPE_UNKNOWN;
    }
    if ( obj_type == H5O_TYPE_DATASET ) {
        hid_t field_type_id;
        field_id = H5Dopen(dset_id, matvar->internal->fieldnames[0], H5P_DEFAULT);
        if ( field_id < 0 ) {
            err = MATIO_E_GENERIC_READ_ERROR;
            goto done_group;
        }
        field_type_id = H5Dget_type(field_id);
        if ( H5T_REFERENCE == H5Tget_class(field_type_id) ) {
            /* Check if the field has the MATLAB_class attribute. If so, it
             * means the structure is a scalar. Otherwise, the dimensions of
             * the field dataset is the dimensions of the structure
             */
            if ( H5Aexists_by_name(field_id, ".", "MATLAB_class", H5P_DEFAULT) ) {
                matvar->rank = 2;
                matvar->dims = (size_t *)malloc(2 * sizeof(*matvar->dims));
                if ( NULL != matvar->dims ) {
                    matvar->dims[0] = 1;
                    matvar->dims[1] = 1;
                    nelems = 1;
                } else {
                    H5Tclose(field_type_id);
                    H5Dclose(field_id);
                    Mat_Critical("Error allocating memory for matvar->dims");
                    err = MATIO_E_OUT_OF_MEMORY;
                    goto done_group;
                }
            } else {
                matvar->dims = Mat_H5ReadDims(field_id, &nelems, &matvar->rank);
                if ( NULL != matvar->dims ) {
                    if ( matvar->rank == 0 ) {
                        free(matvar->dims);
                        matvar->rank = 2;
                        matvar->dims = (size_t *)malloc(2 * sizeof(*matvar->dims));
                        if ( NULL != matvar->dims ) {
                            matvar->dims[0] = 1;
                            matvar->dims[1] = 1;
                            nelems = 1;
                        } else {
                            H5Tclose(field_type_id);
                            H5Dclose(field_id);
                            err = MATIO_E_OUT_OF_MEMORY;
                            goto done_group;
                        }
                    }
                    fields_are_variables = 0;
                } else {
                    H5Tclose(field_type_id);
                    H5Dclose(field_id);
                    err = MATIO_E_OUT_OF_MEMORY;
                    goto done_group;
                }
            }
        } else {
            /* Structure should be a scalar */
            matvar->rank = 2;
            matvar->dims = (size_t *)malloc(2 * sizeof(*matvar->dims));
            if ( NULL != matvar->dims ) {
                matvar->dims[0] = 1;
                matvar->dims[1] = 1;
                nelems = 1;
            } else {
                H5Tclose(field_type_id);
                H5Dclose(field_id);
                Mat_Critical("Error allocating memory for matvar->dims");
                err = MATIO_E_OUT_OF_MEMORY;
                goto done_group;
            }
        }
        H5Tclose(field_type_id);
        H5Dclose(field_id);
    } else {
        /* Structure should be a scalar */
        matvar->rank = 2;
        matvar->dims = (size_t *)malloc(2 * sizeof(*matvar->dims));
        if ( NULL != matvar->dims ) {
            matvar->dims[0] = 1;
            matvar->dims[1] = 1;
            nelems = 1;
        } else {
            Mat_Critical("Error allocating memory for matvar->dims");
            err = MATIO_E_OUT_OF_MEMORY;
            goto done_group;
        }
    }

    if ( nelems < 1 || nfields < 1 )
        goto done_group;

    matvar->data_size = sizeof(*fields);
    {
        size_t nelems_x_nfields;
        err = Mul(&nelems_x_nfields, nelems, nfields);
        err |= Mul(&matvar->nbytes, nelems_x_nfields, matvar->data_size);
        if ( err ) {
            Mat_Critical("Integer multiplication overflow");
            matvar->nbytes = 0;
            goto done_group;
        }
    }
    fields = (matvar_t **)calloc(matvar->nbytes, 1);
    matvar->data = fields;
    if ( NULL != fields ) {
        hsize_t k;
        for ( k = 0; k < nfields; k++ ) {
            herr_t herr;
            H5O_INFO_T object_info;
            fields[k] = NULL;
            object_info.type = H5O_TYPE_UNKNOWN;
            herr = H5OGET_INFO_BY_NAME(dset_id, matvar->internal->fieldnames[k], &object_info,
                                       H5P_DEFAULT);
            if ( herr < 0 ) {
                err = MATIO_E_GENERIC_READ_ERROR;
                break;
            }
            if ( object_info.type == H5O_TYPE_DATASET ) {
                field_id = H5Dopen(dset_id, matvar->internal->fieldnames[k], H5P_DEFAULT);
                if ( field_id < 0 ) {
                    err = MATIO_E_GENERIC_READ_ERROR;
                    break;
                }
                if ( !fields_are_variables ) {
                    hobj_ref_t *ref_ids = (hobj_ref_t *)calloc((size_t)nelems, sizeof(*ref_ids));
                    if ( ref_ids != NULL ) {
                        hsize_t l;
                        hid_t mem_space_id = H5Screate_simple(1, &nelems, NULL);
                        herr = H5Dread(field_id, H5T_STD_REF_OBJ, mem_space_id, H5S_ALL,
                                       H5P_DEFAULT, ref_ids);
                        H5Sclose(mem_space_id);
                        if ( herr < 0 ) {
                            err = MATIO_E_GENERIC_READ_ERROR;
                        } else {
                            for ( l = 0; l < nelems; l++ ) {
                                hid_t ref_id;
                                fields[l * nfields + k] = Mat_VarCalloc();
                                if ( NULL == fields[l * nfields + k] ) {
                                    err = MATIO_E_OUT_OF_MEMORY;
                                    break;
                                }
                                fields[l * nfields + k]->name =
                                    strdup(matvar->internal->fieldnames[k]);
                                if ( NULL == fields[l * nfields + k]->name ) {
                                    err = MATIO_E_OUT_OF_MEMORY;
                                    break;
                                }
                                fields[l * nfields + k]->internal->hdf5_ref = ref_ids[l];
                                /* Closing of ref_id is done in Mat_H5ReadNextReferenceInfo */
                                ref_id = H5RDEREFERENCE(field_id, H5R_OBJECT, ref_ids + l);
                                if ( ref_id < 0 ) {
                                    err = MATIO_E_GENERIC_READ_ERROR;
                                } else {
                                    fields[l * nfields + k]->internal->id = ref_id;
                                    err = Mat_H5ReadNextReferenceInfo(ref_id,
                                                                      fields[l * nfields + k], mat);
                                }
                                if ( err ) {
                                    break;
                                }
                            }
                        }
                        free(ref_ids);
                    } else {
                        err = MATIO_E_OUT_OF_MEMORY;
                    }
                    H5Dclose(field_id);
                } else {
                    fields[k] = Mat_VarCalloc();
                    if ( NULL == fields[k] ) {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                    fields[k]->name = strdup(matvar->internal->fieldnames[k]);
                    if ( NULL == fields[k]->name ) {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                    err = Mat_H5ReadDatasetInfo(mat, fields[k], field_id);
                    if ( MATIO_E_NO_ERROR == err )
                        Mat_H5ReleaseId(fields[k]);
                }
            } else if ( object_info.type == H5O_TYPE_GROUP ) {
                field_id = H5Gopen(dset_id, matvar->internal->fieldnames[k], H5P_DEFAULT);
                if ( -1 < field_id ) {
                    fields[k] = Mat_VarCalloc();
                    if ( NULL == fields[k] ) {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                    fields[k]->name = strdup(matvar->internal->fieldnames[k]);
                    if ( NULL == fields[k]->name ) {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                    err = Mat_H5ReadGroupInfo(mat, fields[k], field_id);
                    if ( MATIO_E_NO_ERROR == err )
                        Mat_H5ReleaseId(fields[k]);
                }
            }
            if ( err ) {
                break;
            }
        }
    } else {
        err = MATIO_E_OUT_OF_MEMORY;
    }

done_group:
    mat->ref_depth--;
    return err;
}

static herr_t
Mat_H5ReadGroupInfoIterate(hid_t dset_id, const char *name, const H5L_info_t *info, void *op_data)
{
    herr_t herr;
    matvar_t *matvar;
    H5O_INFO_T object_info;
    struct ReadGroupInfoIterData *group_data;

    /* Follow only hard links: the others can resolve to objects in other files */
    if ( info->type != H5L_TYPE_HARD )
        return 0;

    object_info.type = H5O_TYPE_UNKNOWN;
    herr = H5OGET_INFO_BY_NAME(dset_id, name, &object_info, H5P_DEFAULT);
    if ( herr < 0 )
        return -1;
    if ( H5O_TYPE_DATASET != object_info.type && H5O_TYPE_GROUP != object_info.type )
        return 0;

    group_data = (struct ReadGroupInfoIterData *)op_data;
    if ( group_data == NULL )
        return -1;
    matvar = group_data->matvar;

    switch ( object_info.type ) {
        case H5O_TYPE_GROUP:
            /* Check that this is not the /#refs# group */
            if ( 0 == strcmp(name, "#refs#") )
                return 0;
            /* Fall through */
        case H5O_TYPE_DATASET:
            if ( matvar != NULL ) {
                matvar->internal->fieldnames[group_data->nfields] = strdup(name);
                if ( NULL == matvar->internal->fieldnames[group_data->nfields] )
                    return -1;
            }
            group_data->nfields++;
            break;
        default:
            /* Not possible to get here */
            break;
    }

    /* Return 0 so H5Literate continues over all structure fields */
    return 0;
}

static int
Mat_H5ReadNextReferenceInfo(hid_t ref_id, matvar_t *matvar, mat_t *mat)
{
    int err;
    if ( ref_id < 0 || matvar == NULL )
        return MATIO_E_NO_ERROR;

    if ( mat->ref_depth >= MAX_REF_DEPTH ) {
        Mat_Critical("Exceeded maximum reference recursion depth");
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    mat->ref_depth++;

    switch ( H5Iget_type(ref_id) ) {
        case H5I_DATASET:
            err = Mat_H5ReadDatasetInfo(mat, matvar, ref_id);
            if ( matvar->internal->id != ref_id ) {
                /* Close dataset and increment count */
                H5Dclose(ref_id);
            }
            break;

        case H5I_GROUP:
            err = Mat_H5ReadGroupInfo(mat, matvar, ref_id);
            break;

        default:
            err = MATIO_E_NO_ERROR;
            break;
    }

    if ( MATIO_E_NO_ERROR == err )
        Mat_H5ReleaseId(matvar);
    mat->ref_depth--;
    return err;
}

/* Validate that an HDF5 datatype is well-formed enough to be read safely.
 */
static int
Mat_H5ValidateDatatype(hid_t type_id)
{
    H5T_class_t tclass = H5Tget_class(type_id);

    switch ( tclass ) {
        case H5T_COMPOUND: {
            int nmembers = H5Tget_nmembers(type_id);
            int i;
            for ( i = 0; i < nmembers; i++ ) {
                hid_t member_id = H5Tget_member_type(type_id, (unsigned)i);
                int err = Mat_H5ValidateDatatype(member_id);
                H5Tclose(member_id);
                if ( err ) {
                    return err;
                }
            }
            return MATIO_E_NO_ERROR;
        }
        case H5T_ARRAY:
        case H5T_VLEN:
        case H5T_ENUM: {
            hid_t super_id = H5Tget_super(type_id);
            int err = Mat_H5ValidateDatatype(super_id);
            H5Tclose(super_id);
            return err;
        }
        case H5T_FLOAT: {
            size_t size = H5Tget_size(type_id);
            size_t prec = H5Tget_precision(type_id);
            size_t spos, epos, esize, mpos, msize;
            if ( 0 == size || 0 == prec || prec > size * 8 ) {
                return MATIO_E_FILE_FORMAT_VIOLATION;
            }
            H5Tget_fields(type_id, &spos, &epos, &esize, &mpos, &msize);
            if ( 0 == esize || epos + esize > size * 8 || mpos + msize > size * 8 ) {
                return MATIO_E_FILE_FORMAT_VIOLATION;
            }
            return MATIO_E_NO_ERROR;
        }
        case H5T_INTEGER: {
            size_t size = H5Tget_size(type_id);
            size_t prec = H5Tget_precision(type_id);
            if ( 0 == size || 0 == prec || prec > size * 8 ||
                 prec > (size_t)(8 * sizeof(uint64_t)) ) {
                return MATIO_E_FILE_FORMAT_VIOLATION;
            }
            return MATIO_E_NO_ERROR;
        }
        default:
            return MATIO_E_NO_ERROR;
    }
}

/* Number of elements a read or write touches: the memory selection, or the whole dataset */
static int
Mat_H5SelectedPoints(hid_t dset_id, hid_t mem_space, hsize_t *nelems)
{
    hssize_t n;

    if ( H5S_ALL == mem_space ) {
        hid_t space_id = H5Dget_space(dset_id);
        n = H5Sget_select_npoints(space_id);
        H5Sclose(space_id);
    } else {
        n = H5Sget_select_npoints(mem_space);
    }
    if ( n < 0 )
        return 1;
    *nelems = (hsize_t)n;
    return 0;
}

/* Read the selected data of a dataset.
 *
 * H5Dread also succeeds if it leaves (parts of) data untouched, i.e., if the
 * dataset has neither storage nor a fill value or if its compound datatype lacks
 * the real or imaginary part. Hence, data must be initialized by the caller.
 */
static int
Mat_H5ReadData(hid_t dset_id, hid_t h5_type, hid_t mem_space, hid_t dset_space, int isComplex,
               void *data)
{
    herr_t herr;

    {
        hid_t file_type_id = H5Dget_type(dset_id);
        int err = Mat_H5ValidateDatatype(file_type_id);
        H5Tclose(file_type_id);
        if ( err ) {
            return MATIO_E_FILE_FORMAT_VIOLATION;
        }
    }

    {
        int err = Mat_H5RejectExternalStorage(dset_id);
        if ( err ) {
            return err;
        }
    }

    if ( !isComplex ) {
        herr = H5Dread(dset_id, h5_type, mem_space, dset_space, H5P_DEFAULT, data);
        if ( herr < 0 ) {
            return MATIO_E_GENERIC_READ_ERROR;
        }
    } else {
        mat_complex_split_t *complex_data = (mat_complex_split_t *)data;
        hid_t h5_complex;
        size_t h5_size = H5Tget_size(h5_type);
        hsize_t nelems = 0, i;
        char *buf = NULL;

        /* One read of the compound: beyond the chunk cache, a second read decompresses
         * chunks again. Zeroed, as H5Dread can leave parts of buf untouched. */
        if ( 0 == Mat_H5SelectedPoints(dset_id, mem_space, &nelems) )
            buf = (char *)calloc((size_t)nelems, 2 * h5_size);
        if ( NULL != buf ) {
            h5_complex = DataType(h5_type, 1);
            herr = H5Dread(dset_id, h5_complex, mem_space, dset_space, H5P_DEFAULT, buf);
            H5Tclose(h5_complex);
            if ( herr < 0 ) {
                free(buf);
                return MATIO_E_GENERIC_READ_ERROR;
            }
            for ( i = 0; i < nelems; i++ ) {
                memcpy((char *)complex_data->Re + i * h5_size, buf + 2 * i * h5_size, h5_size);
                memcpy((char *)complex_data->Im + i * h5_size, buf + (2 * i + 1) * h5_size,
                       h5_size);
            }
            free(buf);
            return MATIO_E_NO_ERROR;
        }

        h5_complex = H5Tcreate(H5T_COMPOUND, h5_size);
        H5Tinsert(h5_complex, "real", 0, h5_type);
        herr = H5Dread(dset_id, h5_complex, mem_space, dset_space, H5P_DEFAULT, complex_data->Re);
        H5Tclose(h5_complex);
        if ( herr < 0 ) {
            return MATIO_E_GENERIC_READ_ERROR;
        }

        h5_complex = H5Tcreate(H5T_COMPOUND, h5_size);
        H5Tinsert(h5_complex, "imag", 0, h5_type);
        herr = H5Dread(dset_id, h5_complex, mem_space, dset_space, H5P_DEFAULT, complex_data->Im);
        H5Tclose(h5_complex);
        if ( herr < 0 ) {
            return MATIO_E_GENERIC_READ_ERROR;
        }
    }

    return MATIO_E_NO_ERROR;
}

/* Set the elements of data that are selected by mem_space to zero */
static int
Mat_H5ZeroData(hid_t h5_type, hid_t mem_space, int isComplex, void *data)
{
    herr_t herr;

    if ( !isComplex ) {
        herr = H5Dfill(NULL, h5_type, data, h5_type, mem_space);
    } else {
        mat_complex_split_t *complex_data = (mat_complex_split_t *)data;
        herr = H5Dfill(NULL, h5_type, complex_data->Re, h5_type, mem_space);
        if ( herr >= 0 )
            herr = H5Dfill(NULL, h5_type, complex_data->Im, h5_type, mem_space);
    }

    return herr < 0 ? MATIO_E_GENERIC_READ_ERROR : MATIO_E_NO_ERROR;
}

/* Close the HDF5 object of a nested variable once its info or data is read, so
 * reading many nested variables does not keep them all open until Mat_VarFree.
 * The object reference in hdf5_ref lets Mat_H5ReopenId open it again. */
static void
Mat_H5ReleaseId(matvar_t *matvar)
{
    if ( matvar->internal->id < 0 ||
         (0 == matvar->internal->hdf5_ref &&
          H5Rcreate(&matvar->internal->hdf5_ref, matvar->internal->id, ".", H5R_OBJECT, -1) < 0) )
        return;
    if ( H5Oclose(matvar->internal->id) >= 0 )
        matvar->internal->id = H5I_INVALID_HID;
}

/* Open the HDF5 object of a variable again after Mat_H5ReleaseId closed it */
static hid_t
Mat_H5ReopenId(mat_t *mat, matvar_t *matvar)
{
    if ( matvar->internal->id < 0 && 0 < matvar->internal->hdf5_ref )
        matvar->internal->id =
            H5RDEREFERENCE(*(hid_t *)mat->fp, H5R_OBJECT, &matvar->internal->hdf5_ref);
    return matvar->internal->id;
}

static int
Mat_H5ReadNextReferenceData(matvar_t *matvar, mat_t *mat)
{
    int err = MATIO_E_NO_ERROR;
    size_t nelems = 1;

    if ( NULL == mat || NULL == matvar )
        return MATIO_E_BAD_ARGUMENT;
    if ( Mat_H5ReopenId(mat, matvar) < 0 )
        return MATIO_E_FAIL_TO_IDENTIFY;

    if ( mat->ref_depth >= MAX_REF_DEPTH ) {
        Mat_Critical("Exceeded maximum reference recursion depth");
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    mat->ref_depth++;

    if ( MAT_C_OPAQUE == matvar->class_type ) {
        /* Read full variable data for opaque objects */
        err = Mat_VarRead73(mat, matvar);
        goto done_ref;
    }

    /* If the datatype with references is a cell, we've already read info into
     * the variable data, so just loop over each cell element and call
     * Mat_H5ReadNextReferenceData on it.
     */
    if ( MAT_C_CELL == matvar->class_type ) {
        size_t i;
        matvar_t **cells;

        if ( NULL == matvar->data ) {
            goto done_ref;
        }
        err = Mat_MulDims(matvar, &nelems);
        if ( err ) {
            goto done_ref;
        }
        cells = (matvar_t **)matvar->data;
        for ( i = 0; i < nelems; i++ ) {
            if ( NULL != cells[i] ) {
                err = Mat_H5ReadNextReferenceData(cells[i], mat);
            }
            if ( err ) {
                break;
            }
        }
        goto done_ref;
    }

    switch ( H5Iget_type(matvar->internal->id) ) {
        case H5I_DATASET: {
            hid_t data_type_id;
            if ( MAT_C_CHAR == matvar->class_type ) {
                matvar->data_size = (int)Mat_SizeOf(matvar->data_type);
                data_type_id = DataType2H5T(matvar->data_type);
            } else if ( MAT_C_STRUCT == matvar->class_type ) {
                /* Empty structure array */
                break;
            } else {
                matvar->data_size = (int)Mat_SizeOfClass(matvar->class_type);
                data_type_id = ClassType2H5T(matvar->class_type);
            }

            err = Mat_MulDims(matvar, &nelems);
            err |= Mul(&matvar->nbytes, nelems, matvar->data_size);
            if ( err || matvar->nbytes < 1 ) {
                H5Dclose(matvar->internal->id);
                matvar->internal->id = H5I_INVALID_HID;
                break;
            }

            if ( !matvar->isComplex ) {
                matvar->data = calloc(matvar->nbytes, 1);
            } else {
                matvar->data = ComplexCalloc(matvar->nbytes);
            }
            if ( NULL != matvar->data ) {
                hid_t mem_space_id = Mat_dims_to_space(matvar->rank, matvar->dims);
                err = Mat_H5ReadData(matvar->internal->id, data_type_id, mem_space_id, H5S_ALL,
                                     matvar->isComplex, matvar->data);
                H5Sclose(mem_space_id);
                if ( err ) {
                    if ( !matvar->isComplex ) {
                        free(matvar->data);
                    } else {
                        ComplexFree((mat_complex_split_t *)matvar->data);
                    }
                    matvar->data = NULL;
                }
            }
            break;
        }
        case H5I_GROUP: {
            if ( MAT_C_SPARSE == matvar->class_type ) {
                err = Mat_VarRead73(mat, matvar);
            } else {
                matvar_t **fields;
                size_t i;

                if ( !matvar->nbytes || !matvar->data_size || NULL == matvar->data )
                    break;
                nelems = matvar->nbytes / matvar->data_size;
                fields = (matvar_t **)matvar->data;
                for ( i = 0; i < nelems; i++ ) {
                    err = Mat_VarRead73(mat, fields[i]);
                    if ( err ) {
                        break;
                    }
                }
            }
            break;
        }
        default:
            break;
    }

done_ref:
    if ( MATIO_E_NO_ERROR == err )
        Mat_H5ReleaseId(matvar);
    mat->ref_depth--;
    return err;
}

static int
Mat_H5WriteData(hid_t dset_id, hid_t h5_type, hid_t mem_space, hid_t dset_space, int isComplex,
                void *data)
{
    int err = MATIO_E_NO_ERROR;

    if ( !isComplex ) {
        if ( 0 > H5Dwrite(dset_id, h5_type, mem_space, dset_space, H5P_DEFAULT, data) )
            err = MATIO_E_GENERIC_WRITE_ERROR;
    } else {
        mat_complex_split_t *complex_data = (mat_complex_split_t *)data;
        hid_t h5_complex;
        size_t h5_size = H5Tget_size(h5_type);
        hsize_t nelems = 0, i;
        char *buf = NULL;

        /* One write of the compound: beyond the chunk cache, a second write compresses
         * chunks again */
        if ( 0 == Mat_H5SelectedPoints(dset_id, mem_space, &nelems) )
            buf = (char *)calloc((size_t)nelems, 2 * h5_size);
        if ( NULL != buf ) {
            for ( i = 0; i < nelems; i++ ) {
                memcpy(buf + 2 * i * h5_size, (const char *)complex_data->Re + i * h5_size,
                       h5_size);
                memcpy(buf + (2 * i + 1) * h5_size, (const char *)complex_data->Im + i * h5_size,
                       h5_size);
            }
            h5_complex = DataType(h5_type, 1);
            err = Mat_H5WriteData(dset_id, h5_complex, mem_space, dset_space, 0, buf);
            H5Tclose(h5_complex);
            free(buf);
            return err;
        }

        /* Write real part of dataset */
        h5_complex = H5Tcreate(H5T_COMPOUND, h5_size);
        H5Tinsert(h5_complex, "real", 0, h5_type);
        err = Mat_H5WriteData(dset_id, h5_complex, mem_space, dset_space, 0, complex_data->Re);
        H5Tclose(h5_complex);

        /* Write imaginary part of dataset */
        h5_complex = H5Tcreate(H5T_COMPOUND, h5_size);
        H5Tinsert(h5_complex, "imag", 0, h5_type);
        err += Mat_H5WriteData(dset_id, h5_complex, mem_space, dset_space, 0, complex_data->Im);
        H5Tclose(h5_complex);
    }

    return err;
}

static int
Mat_H5WriteAppendData(hid_t id, hid_t h5_type, int mrank, const char *name, const size_t *mdims,
                      hsize_t *dims, int dim, int isComplex, void *data)
{
    int err = MATIO_E_NO_ERROR;
    hid_t dset_id, space_id;
    int rank;

    if ( dim < 1 || dim > mrank )
        return MATIO_E_BAD_ARGUMENT;

    /* Do not append to a dataset of another file */
    if ( 0 > Mat_H5CheckHardLink(id, name) )
        return MATIO_E_FILE_FORMAT_VIOLATION;

    dset_id = H5Dopen(id, name, H5P_DEFAULT);
    if ( dset_id < 0 ) {
        return MATIO_E_GENERIC_READ_ERROR;
    }
    space_id = H5Dget_space(dset_id);
    rank = H5Sget_simple_extent_ndims(space_id);
    if ( rank == mrank ) {
        hsize_t *size_offset_dims;
        size_offset_dims = (hsize_t *)malloc(rank * sizeof(*size_offset_dims));
        if ( NULL != size_offset_dims ) {
            hsize_t offset;
            hid_t mspace_id;
            int k;

            if ( H5Sget_simple_extent_dims(space_id, size_offset_dims, NULL) >= 0 ) {
                offset = size_offset_dims[rank - dim];
                size_offset_dims[rank - dim] += mdims[dim - 1];
                H5Dset_extent(dset_id, size_offset_dims);
                for ( k = 0; k < rank; k++ ) {
                    size_offset_dims[k] = 0;
                }
                size_offset_dims[rank - dim] = offset;
                /* Need to reopen */
                H5Sclose(space_id);
                space_id = H5Dget_space(dset_id);
                H5Sselect_hyperslab(space_id, H5S_SELECT_SET, size_offset_dims, NULL, dims, NULL);
                free(size_offset_dims);
                mspace_id = H5Screate_simple(rank, dims, NULL);
                err = Mat_H5WriteData(dset_id, h5_type, mspace_id, space_id, isComplex, data);
                H5Sclose(mspace_id);
            } else {
                err = MATIO_E_GENERIC_WRITE_ERROR;
            }
        } else {
            err = MATIO_E_OUT_OF_MEMORY;
        }
    } else {
        err = MATIO_E_GENERIC_WRITE_ERROR;
    }
    H5Sclose(space_id);
    H5Dclose(dset_id);

    return err;
}

static int
Mat_VarWriteRef(hid_t id, matvar_t *matvar, enum matio_compression compression, hid_t *refs_id,
                hobj_ref_t *ref, hsize_t *num_refs_p)
{
    int err;
    char obj_name[64];
    hsize_t num_refs;

    if ( NULL != num_refs_p ) {
        num_refs = *num_refs_p;
    } else {
        H5G_info_t group_info = {0};
        if ( H5Gget_info(*refs_id, &group_info) < 0 )
            return MATIO_E_BAD_ARGUMENT;
        num_refs = group_info.nlinks;
    }

    mat_snprintf(obj_name, sizeof(obj_name), "%llu", (unsigned long long)num_refs);
    if ( NULL != matvar )
        matvar->compression = compression;
    err = Mat_VarWriteNext73(*refs_id, matvar, obj_name, refs_id);
    if ( !err ) {
        mat_snprintf(obj_name, sizeof(obj_name), "/#refs#/%llu", (unsigned long long)num_refs);
        H5Rcreate(ref, id, obj_name, H5R_OBJECT, -1);
        if ( NULL != num_refs_p ) {
            if ( NULL != matvar &&
                 (matvar->class_type == MAT_C_STRUCT || matvar->class_type == MAT_C_CELL) ) {
                /* Compound types may recursively add refs; re-query actual count */
                H5G_info_t group_info = {0};
                H5Gget_info(*refs_id, &group_info);
                *num_refs_p = group_info.nlinks;
            } else {
                (*num_refs_p)++;
            }
        }
    }
    return err;
}

static int
Mat_VarWriteEmpty(hid_t id, matvar_t *matvar, const char *name, const char *class_name)
{
    int err = MATIO_E_NO_ERROR;
    hsize_t rank = matvar->rank;
    unsigned empty = 1;
    hid_t mspace_id, dset_id, attr_type_id, aspace_id, attr_id;

    mspace_id = H5Screate_simple(1, &rank, NULL);
    dset_id =
        H5Dcreate(id, name, H5T_NATIVE_HSIZE, mspace_id, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    attr_type_id = H5Tcopy(H5T_C_S1);
    H5Tset_size(attr_type_id, strlen(class_name));
    aspace_id = H5Screate(H5S_SCALAR);
    attr_id = H5Acreate(dset_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
    if ( 0 > H5Awrite(attr_id, attr_type_id, class_name) )
        err = MATIO_E_GENERIC_WRITE_ERROR;
    H5Sclose(aspace_id);
    H5Aclose(attr_id);
    H5Tclose(attr_type_id);

    if ( !err ) {
        if ( 0 == strcmp(class_name, "struct") ) {
            /* Write the fields attribute */
            hsize_t nfields = matvar->internal->num_fields;
            if ( nfields ) {
                hvl_t *fieldnames = (hvl_t *)malloc((size_t)nfields * sizeof(*fieldnames));
                if ( NULL != fieldnames ) {
                    hid_t str_type_id, fieldnames_id;
                    hsize_t k;

                    str_type_id = H5Tcopy(H5T_C_S1);
                    for ( k = 0; k < nfields; k++ ) {
                        fieldnames[k].len = strlen(matvar->internal->fieldnames[k]);
                        fieldnames[k].p = matvar->internal->fieldnames[k];
                    }
                    H5Tset_size(str_type_id, 1);
                    fieldnames_id = H5Tvlen_create(str_type_id);
                    aspace_id = H5Screate_simple(1, &nfields, NULL);
                    attr_id = H5Acreate(dset_id, "MATLAB_fields", fieldnames_id, aspace_id,
                                        H5P_DEFAULT, H5P_DEFAULT);
                    if ( 0 > H5Awrite(attr_id, fieldnames_id, fieldnames) )
                        err = MATIO_E_GENERIC_WRITE_ERROR;
                    H5Aclose(attr_id);
                    H5Sclose(aspace_id);
                    H5Tclose(fieldnames_id);
                    H5Tclose(str_type_id);
                    free(fieldnames);
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                }
            }
        } else if ( 0 == strcmp(class_name, "logical") ) {
            /* Write the MATLAB_int_decode attribute */
            int int_decode = 1;
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(dset_id, "MATLAB_int_decode", H5T_NATIVE_INT, aspace_id,
                                H5P_DEFAULT, H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, H5T_NATIVE_INT, &int_decode) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Sclose(aspace_id);
            H5Aclose(attr_id);
        }

        if ( !err ) {
            /* Write the empty attribute */
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(dset_id, "MATLAB_empty", H5T_NATIVE_UINT, aspace_id, H5P_DEFAULT,
                                H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, H5T_NATIVE_UINT, &empty) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Sclose(aspace_id);
            H5Aclose(attr_id);
        }

        if ( !err ) {
            /* Write the dimensions as the data */
            if ( 0 >
                 H5Dwrite(dset_id, SizeType2H5T(), H5S_ALL, H5S_ALL, H5P_DEFAULT, matvar->dims) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
        }
    }
    H5Dclose(dset_id);
    H5Sclose(mspace_id);

    return err;
}

/** @if mat_devman
 * @brief Writes a cell array matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the cell array variable
 * @param name Name of the HDF dataset
 * @param refs_id pointer to the id of the /#refs# group in HDF5
 * @param dims array of permuted dimensions
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteCell73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id, hsize_t *dims)
{
    int k;
    hsize_t nelems = 1, l;
    matvar_t **cells;
    int err = MATIO_E_NO_ERROR;

    cells = (matvar_t **)matvar->data;
    for ( k = 0; k < matvar->rank; k++ )
        nelems *= dims[k];

    if ( 0 == nelems || NULL == matvar->data ) {
        err = Mat_VarWriteEmpty(id, matvar, name, ClassNames[matvar->class_type]);
    } else {
        if ( *refs_id < 0 ) {
            const int refs_link = Mat_H5CheckHardLink(id, "/#refs#");
            if ( 0 < refs_link ) {
                *refs_id = H5Gopen(id, "/#refs#", H5P_DEFAULT);
            } else if ( 0 == refs_link ) {
                *refs_id = Mat_CreateRefsGroup(id);
            }
        }
        if ( *refs_id > -1 ) {
            hobj_ref_t *refs = (hobj_ref_t *)malloc((size_t)nelems * sizeof(*refs));
            if ( NULL != refs ) {
                hid_t mspace_id = H5Screate_simple(matvar->rank, dims, NULL);
                hid_t dset_id = H5Dcreate(id, name, H5T_STD_REF_OBJ, mspace_id, H5P_DEFAULT,
                                          H5P_DEFAULT, H5P_DEFAULT);
                H5G_info_t group_info = {0};
                hsize_t num_refs;
                H5Gget_info(*refs_id, &group_info);
                num_refs = group_info.nlinks;

                for ( l = 0; l < nelems; l++ ) {
                    err = Mat_VarWriteRef(id, cells[l], matvar->compression, refs_id, refs + l,
                                          &num_refs);
                    if ( err )
                        break;
                }
                if ( !err ) {
                    err = Mat_H5WriteData(dset_id, H5T_STD_REF_OBJ, H5S_ALL, H5S_ALL, 0, refs);

                    if ( !err ) {
                        hid_t attr_id, aspace_id;
                        hid_t str_type_id = H5Tcopy(H5T_C_S1);
                        H5Tset_size(str_type_id, 4);
                        aspace_id = H5Screate(H5S_SCALAR);
                        attr_id = H5Acreate(dset_id, "MATLAB_class", str_type_id, aspace_id,
                                            H5P_DEFAULT, H5P_DEFAULT);
                        if ( 0 > H5Awrite(attr_id, str_type_id, "cell") )
                            err = MATIO_E_GENERIC_WRITE_ERROR;
                        H5Aclose(attr_id);
                        H5Sclose(aspace_id);
                        H5Tclose(str_type_id);
                    }
                }
                H5Dclose(dset_id);
                free(refs);
                H5Sclose(mspace_id);
            } else {
                err = MATIO_E_OUT_OF_MEMORY;
            }
        } else {
            err = MATIO_E_OUTPUT_BAD_DATA;
        }
    }

    return err;
}

/** @if mat_devman
 * @brief Writes a character matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the character variable
 * @param name Name of the HDF dataset
 * @param dims array of permuted dimensions
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteChar73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims)
{
    int err = MATIO_E_NO_ERROR, k;
    hsize_t nelems = 1;
    mat_uint16_t *u16 = NULL;
    hid_t h5type;

    for ( k = 0; k < matvar->rank; k++ ) {
        nelems *= dims[k];
    }

    if ( 0 == nelems || NULL == matvar->data ) {
        err = Mat_VarWriteEmpty(id, matvar, name, ClassNames[matvar->class_type]);
    } else {
        int matlab_int_decode = 2;
        hid_t mspace_id, dset_id, attr_type_id, attr_id, aspace_id;

        mspace_id = H5Screate_simple(matvar->rank, dims, NULL);
        switch ( matvar->data_type ) {
            case MAT_T_UTF32:
            case MAT_T_INT32:
            case MAT_T_UINT32:
                /* Not sure matlab will actually handle this */
                dset_id = H5Dcreate(id, name, ClassType2H5T(MAT_C_UINT32), mspace_id, H5P_DEFAULT,
                                    H5P_DEFAULT, H5P_DEFAULT);
                break;
            case MAT_T_UTF16:
            case MAT_T_UTF8:
            case MAT_T_INT16:
            case MAT_T_UINT16:
            case MAT_T_INT8:
            case MAT_T_UINT8:
                dset_id = H5Dcreate(id, name, ClassType2H5T(MAT_C_UINT16), mspace_id, H5P_DEFAULT,
                                    H5P_DEFAULT, H5P_DEFAULT);
                break;
            default:
                H5Sclose(mspace_id);
                return MATIO_E_OUTPUT_BAD_DATA;
        }
        attr_type_id = H5Tcopy(H5T_C_S1);
        H5Tset_size(attr_type_id, strlen(ClassNames[matvar->class_type]));
        aspace_id = H5Screate(H5S_SCALAR);
        attr_id =
            H5Acreate(dset_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
        if ( 0 > H5Awrite(attr_id, attr_type_id, ClassNames[matvar->class_type]) )
            err = MATIO_E_GENERIC_WRITE_ERROR;
        H5Aclose(attr_id);
        H5Tclose(attr_type_id);

        if ( !err ) {
            attr_type_id = H5Tcopy(H5T_NATIVE_INT);
            attr_id = H5Acreate(dset_id, "MATLAB_int_decode", attr_type_id, aspace_id, H5P_DEFAULT,
                                H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, attr_type_id, &matlab_int_decode) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Aclose(attr_id);
            H5Tclose(attr_type_id);
        }
        H5Sclose(aspace_id);

        h5type = DataType2H5T(matvar->data_type);
        if ( !err && matvar->data_type == MAT_T_UTF8 ) {
            /* Convert to UTF-16 */
            h5type = H5T_NATIVE_UINT16;
            /* The loop below emits one code unit per decoded UTF-8 code point
             * and walks matvar->nbytes input bytes, so the number of writes is
             * bounded by nbytes, which can exceed nelems when the variable was
             * read from a file whose declared dimensions undercount its bytes.
             */
            u16 = (mat_uint16_t *)calloc(matvar->nbytes, sizeof(mat_uint16_t));
            if ( u16 != NULL ) {
                const mat_uint8_t *data = (const mat_uint8_t *)matvar->data;
                size_t i, j = 0;
                for ( i = 0; i < matvar->nbytes; i++ ) {
                    const mat_uint8_t c = data[i];
                    const size_t len = Mat_Utf8SeqLen(c);
                    if ( len == 1 ) { /* ASCII */
                        u16[j] = (mat_uint16_t)c;
                    } else if ( len == 2 && i + 2 <= matvar->nbytes ) { /* Extended ASCII */
                        const mat_uint16_t _a = (mat_uint16_t)(c & 0x1F);
                        const mat_uint16_t _b = (mat_uint16_t)(data[i + 1] & 0x3F);
                        u16[j] = (_a << 6) | _b;
                        i = i + 1;
                    } else if ( len == 3 && i + 3 <= matvar->nbytes ) { /* BMP */
                        const mat_uint16_t _a = (mat_uint16_t)(c & 0xF);
                        const mat_uint16_t _b = (mat_uint16_t)(data[i + 1] & 0x3C) >> 2;
                        const mat_uint16_t _c = (mat_uint16_t)(data[i + 1] & 0x3);
                        const mat_uint16_t _d = (mat_uint16_t)(data[i + 2] & 0x30) >> 4;
                        const mat_uint16_t _e = (mat_uint16_t)(data[i + 2] & 0xF);
                        u16[j] = (_a << 12) | (_b << 8) | (_c << 6) | (_d << 4) | _e;
                        i = i + 2;
                    } else { /* Full UTF-8 or invalid lead byte */
                        err = MATIO_E_OPERATION_NOT_SUPPORTED;
                        break;
                    }
                    j++;
                }
            } else {
                err = MATIO_E_OUT_OF_MEMORY;
            }
        }

        if ( !err ) {
            void *data = matvar->data_type == MAT_T_UTF8 ? u16 : matvar->data;
            if ( 0 > H5Dwrite(dset_id, h5type, H5S_ALL, H5S_ALL, H5P_DEFAULT, (void *)data) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
        }
        free(u16);
        H5Dclose(dset_id);
        H5Sclose(mspace_id);
    }

    return err;
}

static int
Mat_WriteEmptyVariable73(hid_t id, const char *name, hsize_t rank, size_t *dims)
{
    int err = MATIO_E_NO_ERROR;
    unsigned empty = 1;
    size_t zero_dims[2] = {0, 0};
    hid_t mspace_id, dset_id;

    if ( 0 == rank || NULL == dims ) {
        /* An unassigned element arrives without dimensions, MATLAB stores [0 0] */
        rank = 2;
        dims = zero_dims;
    }
    mspace_id = H5Screate_simple(1, &rank, NULL);
    dset_id =
        H5Dcreate(id, name, H5T_NATIVE_HSIZE, mspace_id, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if ( dset_id > -1 ) {
        hid_t attr_type_id, attr_id, aspace_id;

        attr_type_id = H5Tcopy(H5T_C_S1);
        H5Tset_size(attr_type_id, 6);
        aspace_id = H5Screate(H5S_SCALAR);
        attr_id =
            H5Acreate(dset_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
        if ( 0 > H5Awrite(attr_id, attr_type_id, "double") )
            err = MATIO_E_GENERIC_WRITE_ERROR;
        H5Sclose(aspace_id);
        H5Aclose(attr_id);
        H5Tclose(attr_type_id);

        if ( !err ) {
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(dset_id, "MATLAB_empty", H5T_NATIVE_UINT, aspace_id, H5P_DEFAULT,
                                H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, H5T_NATIVE_UINT, &empty) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Sclose(aspace_id);
            H5Aclose(attr_id);
        }

        if ( !err ) {
            /* Write the dimensions as the data */
            if ( 0 > H5Dwrite(dset_id, SizeType2H5T(), H5S_ALL, H5S_ALL, H5P_DEFAULT, dims) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
        }
        H5Dclose(dset_id);
    } else {
        err = MATIO_E_OUTPUT_BAD_DATA;
    }
    H5Sclose(mspace_id);

    return err;
}

/** @if mat_devman
 * @brief Writes a logical matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the logical variable
 * @param name Name of the HDF dataset
 * @param dims array of permuted dimensions
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteLogical73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims)
{
    int err = MATIO_E_NO_ERROR, k;
    hsize_t nelems = 1;
    hid_t plist;

    for ( k = 0; k < matvar->rank; k++ ) {
        nelems *= dims[k];
    }

    if ( matvar->compression == MAT_COMPRESSION_ZLIB ) {
        plist = H5Pcreate(H5P_DATASET_CREATE);
        if ( MAX_RANK >= matvar->rank ) {
            hsize_t chunk_dims[MAX_RANK];
            Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
            H5Pset_chunk(plist, matvar->rank, chunk_dims);
        } else {
            hsize_t *chunk_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
            if ( NULL != chunk_dims ) {
                Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
                H5Pset_chunk(plist, matvar->rank, chunk_dims);
                free(chunk_dims);
            } else {
                H5Pclose(plist);
                return MATIO_E_OUT_OF_MEMORY;
            }
        }
        H5Pset_deflate(plist, MAT73_DEFLATE_LEVEL);
    } else {
        plist = H5P_DEFAULT;
    }

    if ( 0 == nelems || NULL == matvar->data ) {
        err = Mat_VarWriteEmpty(id, matvar, name, "logical");
    } else {
        int int_decode = 1;
        hid_t mspace_id, dset_id, attr_type_id, attr_id, aspace_id;

        mspace_id = H5Screate_simple(matvar->rank, dims, NULL);
        /* Note that MATLAB only recognizes uint8 as logical */
        dset_id = H5Dcreate(id, name, ClassType2H5T(MAT_C_UINT8), mspace_id, H5P_DEFAULT, plist,
                            H5P_DEFAULT);
        attr_type_id = H5Tcopy(H5T_C_S1);
        H5Tset_size(attr_type_id, 7);
        aspace_id = H5Screate(H5S_SCALAR);
        attr_id =
            H5Acreate(dset_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
        if ( 0 > H5Awrite(attr_id, attr_type_id, "logical") )
            err = MATIO_E_GENERIC_WRITE_ERROR;
        H5Sclose(aspace_id);
        H5Aclose(attr_id);
        H5Tclose(attr_type_id);

        if ( !err ) {
            /* Write the MATLAB_int_decode attribute */
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(dset_id, "MATLAB_int_decode", H5T_NATIVE_INT, aspace_id,
                                H5P_DEFAULT, H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, H5T_NATIVE_INT, &int_decode) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Sclose(aspace_id);
            H5Aclose(attr_id);
        }

        if ( !err ) {
            if ( 0 > H5Dwrite(dset_id, DataType2H5T(matvar->data_type), H5S_ALL, H5S_ALL,
                              H5P_DEFAULT, matvar->data) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
        }
        H5Dclose(dset_id);
        H5Sclose(mspace_id);
    }

    if ( H5P_DEFAULT != plist )
        H5Pclose(plist);

    return err;
}

/** @if mat_devman
 * @brief Writes a numeric matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the numeric variable
 * @param name Name of the HDF dataset
 * @param dims array of permuted dimensions
 * @param max_dims maximum dimensions
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteNumeric73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims,
                      hsize_t *max_dims)
{
    int err = MATIO_E_NO_ERROR, k;
    hsize_t nelems = 1;
    hid_t plist;

    for ( k = 0; k < matvar->rank; k++ ) {
        nelems *= dims[k];
    }

    if ( matvar->compression || NULL != max_dims ) {
        plist = H5Pcreate(H5P_DATASET_CREATE);
        if ( MAX_RANK >= matvar->rank ) {
            hsize_t chunk_dims[MAX_RANK];
            Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
            H5Pset_chunk(plist, matvar->rank, chunk_dims);
        } else {
            hsize_t *chunk_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
            if ( NULL != chunk_dims ) {
                Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
                H5Pset_chunk(plist, matvar->rank, chunk_dims);
                free(chunk_dims);
            } else {
                H5Pclose(plist);
                return MATIO_E_OUT_OF_MEMORY;
            }
        }
        if ( matvar->compression == MAT_COMPRESSION_ZLIB )
            H5Pset_deflate(plist, MAT73_DEFLATE_LEVEL);
    } else {
        plist = H5P_DEFAULT;
    }

    if ( 0 == nelems || NULL == matvar->data ) {
        err = Mat_VarWriteEmpty(id, matvar, name, ClassNames[matvar->class_type]);
    } else {
        hid_t mspace_id, dset_id, attr_type_id, attr_id, aspace_id;
        hid_t h5_type = ClassType2H5T(matvar->class_type);
        hid_t h5_dtype = DataType(h5_type, matvar->isComplex);

        mspace_id = H5Screate_simple(matvar->rank, dims, max_dims);
        dset_id = H5Dcreate(id, name, h5_dtype, mspace_id, H5P_DEFAULT, plist, H5P_DEFAULT);
        attr_type_id = H5Tcopy(H5T_C_S1);
        H5Tset_size(attr_type_id, strlen(ClassNames[matvar->class_type]));
        aspace_id = H5Screate(H5S_SCALAR);
        attr_id =
            H5Acreate(dset_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
        if ( 0 > H5Awrite(attr_id, attr_type_id, ClassNames[matvar->class_type]) )
            err = MATIO_E_GENERIC_WRITE_ERROR;
        H5Sclose(aspace_id);
        H5Aclose(attr_id);
        H5Tclose(attr_type_id);
        H5Tclose(h5_dtype);
        if ( !err ) {
            err = Mat_H5WriteData(dset_id, h5_type, H5S_ALL, H5S_ALL, matvar->isComplex,
                                  matvar->data);
        }
        H5Dclose(dset_id);
        H5Sclose(mspace_id);
    }

    if ( H5P_DEFAULT != plist )
        H5Pclose(plist);

    return err;
}

/** @if mat_devman
 * @brief Writes/appends a numeric matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the numeric variable
 * @param name Name of the HDF dataset
 * @param dims array of permuted dimensions
 * @param dim dimension to append data
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteAppendNumeric73(hid_t id, matvar_t *matvar, const char *name, hsize_t *dims, int dim)
{
    int err = MATIO_E_NO_ERROR, k;
    hsize_t nelems = 1;

    for ( k = 0; k < matvar->rank; k++ ) {
        nelems *= dims[k];
    }

    if ( 0 != nelems && NULL != matvar->data ) {
        if ( H5Lexists(id, matvar->name, H5P_DEFAULT) ) {
            err = Mat_H5WriteAppendData(id, ClassType2H5T(matvar->class_type), matvar->rank,
                                        matvar->name, matvar->dims, dims, dim, matvar->isComplex,
                                        matvar->data);
        } else {
            /* Create with unlimited number of dimensions */
            if ( MAX_RANK >= matvar->rank ) {
                hsize_t max_dims[MAX_RANK];
                for ( k = 0; k < matvar->rank; k++ ) {
                    max_dims[k] = H5S_UNLIMITED;
                }
                err = Mat_VarWriteNumeric73(id, matvar, name, dims, max_dims);
            } else {
                hsize_t *max_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
                if ( NULL != max_dims ) {
                    for ( k = 0; k < matvar->rank; k++ ) {
                        max_dims[k] = H5S_UNLIMITED;
                    }
                    err = Mat_VarWriteNumeric73(id, matvar, name, dims, max_dims);
                    free(max_dims);
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                }
            }
        }
    } else {
        err = MATIO_E_OUTPUT_BAD_DATA;
    }

    return err;
}

/** @if mat_devman
 * @brief Writes a sparse matrix variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the structure variable
 * @param name Name of the HDF dataset
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteSparse73(hid_t id, matvar_t *matvar, const char *name)
{
    int err = MATIO_E_NO_ERROR;
    hid_t sparse_id;

    if ( NULL == matvar->data )
        return MATIO_E_OUTPUT_BAD_DATA;

    sparse_id = H5Gcreate(id, name, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
    if ( sparse_id < 0 ) {
        Mat_Critical("Error creating group for sparse array %s", matvar->name);
        err = MATIO_E_OUTPUT_BAD_DATA;
    } else {
        hid_t size_type_id, h5_type, h5_dtype;
        hid_t mspace_id, dset_id, attr_type_id, attr_id, aspace_id;
        mat_sparse_t *sparse;
        hsize_t nir, njc, ndata;
        mat_uint64_t sparse_attr_value;
        enum matio_classes class_type;

        sparse = (mat_sparse_t *)matvar->data;
        class_type = DataType2ClassType(matvar->data_type);
        attr_type_id = H5Tcopy(H5T_C_S1);
        H5Tset_size(attr_type_id, matvar->isLogical ? 7 : strlen(ClassNames[class_type]));
        aspace_id = H5Screate(H5S_SCALAR);
        attr_id =
            H5Acreate(sparse_id, "MATLAB_class", attr_type_id, aspace_id, H5P_DEFAULT, H5P_DEFAULT);
        if ( 0 > H5Awrite(attr_id, attr_type_id,
                          matvar->isLogical ? "logical" : ClassNames[class_type]) )
            err = MATIO_E_GENERIC_WRITE_ERROR;
        H5Sclose(aspace_id);
        H5Aclose(attr_id);
        H5Tclose(attr_type_id);

        if ( !err ) {
            if ( matvar->isLogical ) {
                /* Write the MATLAB_int_decode attribute */
                int int_decode = 1;
                aspace_id = H5Screate(H5S_SCALAR);
                attr_id = H5Acreate(sparse_id, "MATLAB_int_decode", H5T_NATIVE_INT, aspace_id,
                                    H5P_DEFAULT, H5P_DEFAULT);
                if ( 0 > H5Awrite(attr_id, H5T_NATIVE_INT, &int_decode) )
                    err = MATIO_E_GENERIC_WRITE_ERROR;
                H5Sclose(aspace_id);
                H5Aclose(attr_id);
            }
        }

        if ( !err ) {
            sparse_attr_value = matvar->dims[0];
            size_type_id = ClassType2H5T(MAT_C_UINT64);
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(sparse_id, "MATLAB_sparse", size_type_id, aspace_id, H5P_DEFAULT,
                                H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, size_type_id, &sparse_attr_value) )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Sclose(aspace_id);
            H5Aclose(attr_id);
        }

        if ( !err && sparse->ndata > 0 ) {
            ndata = sparse->ndata;
            h5_type = DataType2H5T(matvar->data_type);
            h5_dtype = DataType(h5_type, matvar->isComplex);
            mspace_id = H5Screate_simple(1, &ndata, NULL);
            dset_id = H5Dcreate(sparse_id, "data", h5_dtype, mspace_id, H5P_DEFAULT, H5P_DEFAULT,
                                H5P_DEFAULT);
            H5Tclose(h5_dtype);
            err = Mat_H5WriteData(dset_id, h5_type, H5S_ALL, H5S_ALL, matvar->isComplex,
                                  sparse->data);
            H5Dclose(dset_id);
            H5Sclose(mspace_id);
        }

        if ( !err && sparse->nir > 0 ) {
            nir = sparse->nir;
            mspace_id = H5Screate_simple(1, &nir, NULL);
            dset_id = H5Dcreate(sparse_id, "ir", size_type_id, mspace_id, H5P_DEFAULT, H5P_DEFAULT,
                                H5P_DEFAULT);
            err = Mat_H5WriteData(dset_id, H5T_NATIVE_UINT, H5S_ALL, H5S_ALL, 0, sparse->ir);
            H5Dclose(dset_id);
            H5Sclose(mspace_id);
        }

        if ( !err ) {
            njc = sparse->njc;
            mspace_id = H5Screate_simple(1, &njc, NULL);
            dset_id = H5Dcreate(sparse_id, "jc", size_type_id, mspace_id, H5P_DEFAULT, H5P_DEFAULT,
                                H5P_DEFAULT);
            err = Mat_H5WriteData(dset_id, H5T_NATIVE_UINT, H5S_ALL, H5S_ALL, 0, sparse->jc);
            H5Dclose(dset_id);
            H5Sclose(mspace_id);
        }
        H5Gclose(sparse_id);
    }

    return err;
}

/** @if mat_devman
 * @brief Writes a structure matlab variable to the specified HDF id with the
 *        given name
 *
 * @ingroup mat_internal
 * @param id HDF id of the parent object
 * @param matvar pointer to the structure variable
 * @param name Name of the HDF dataset
 * @param refs_id pointer to the id of the /#refs# group in HDF5
 * @param dims array of permuted dimensions
 * @param max_dims maximum dimensions
 * @retval 0 on success
 * @endif
 */
static int
Mat_VarWriteStruct73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id, hsize_t *dims,
                     hsize_t *max_dims)
{
    int err;
    hsize_t nelems;

    {
        size_t tmp = 1;
        err = Mat_MulDims(matvar, &tmp);
        nelems = (hsize_t)tmp;
    }

    if ( err || 0 == nelems || NULL == matvar->data ) {
        err = Mat_VarWriteEmpty(id, matvar, name, ClassNames[matvar->class_type]);
    } else {
        hid_t struct_id = H5Gcreate(id, name, H5P_DEFAULT, H5P_DEFAULT, H5P_DEFAULT);
        if ( struct_id < 0 ) {
            Mat_Critical("Error creating group for struct %s", name);
            err = MATIO_E_OUTPUT_BAD_DATA;
        } else {
            hid_t attr_id, aspace_id;
            hid_t str_type_id;
            matvar_t **fields = (matvar_t **)matvar->data;
            hsize_t nfields = matvar->internal->num_fields, k;

            str_type_id = H5Tcopy(H5T_C_S1);
            H5Tset_size(str_type_id, 6);
            aspace_id = H5Screate(H5S_SCALAR);
            attr_id = H5Acreate(struct_id, "MATLAB_class", str_type_id, aspace_id, H5P_DEFAULT,
                                H5P_DEFAULT);
            if ( 0 > H5Awrite(attr_id, str_type_id, "struct") )
                err = MATIO_E_GENERIC_WRITE_ERROR;
            H5Aclose(attr_id);
            H5Sclose(aspace_id);

            /* Structure with no fields */
            if ( nfields == 0 ) {
                H5Gclose(struct_id);
                H5Tclose(str_type_id);
                return err;
            }

            if ( !err ) {
                hvl_t *fieldnames = (hvl_t *)malloc((size_t)nfields * sizeof(*fieldnames));
                if ( NULL != fieldnames ) {
                    hid_t fieldnames_id;
                    for ( k = 0; k < nfields; k++ ) {
                        fieldnames[k].len = strlen(matvar->internal->fieldnames[k]);
                        fieldnames[k].p = matvar->internal->fieldnames[k];
                    }
                    H5Tset_size(str_type_id, 1);
                    fieldnames_id = H5Tvlen_create(str_type_id);
                    aspace_id = H5Screate_simple(1, &nfields, NULL);
                    attr_id = H5Acreate(struct_id, "MATLAB_fields", fieldnames_id, aspace_id,
                                        H5P_DEFAULT, H5P_DEFAULT);
                    if ( 0 > H5Awrite(attr_id, fieldnames_id, fieldnames) )
                        err = MATIO_E_GENERIC_WRITE_ERROR;
                    H5Aclose(attr_id);
                    H5Sclose(aspace_id);
                    H5Tclose(fieldnames_id);
                    H5Tclose(str_type_id);
                    free(fieldnames);
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                }
            }

            if ( !err ) {
                if ( 1 == nelems && NULL == max_dims ) {
                    for ( k = 0; k < nfields; k++ ) {
                        if ( NULL != fields[k] )
                            fields[k]->compression = matvar->compression;
                        err = Mat_VarWriteNext73(struct_id, fields[k],
                                                 matvar->internal->fieldnames[k], refs_id);
                    }
                } else {
                    if ( *refs_id < 0 ) {
                        const int refs_link = Mat_H5CheckHardLink(id, "/#refs#");
                        if ( 0 < refs_link ) {
                            *refs_id = H5Gopen(id, "/#refs#", H5P_DEFAULT);
                        } else if ( 0 == refs_link ) {
                            *refs_id = Mat_CreateRefsGroup(id);
                        }
                    }
                    if ( *refs_id > -1 ) {
                        hid_t plist = H5P_DEFAULT;
                        hobj_ref_t **refs = (hobj_ref_t **)calloc((size_t)nfields, sizeof(*refs));
                        if ( NULL != refs ) {
                            hsize_t l;
                            for ( l = 0; l < nfields; l++ ) {
                                refs[l] = (hobj_ref_t *)calloc((size_t)nelems, sizeof(*refs[l]));
                                if ( NULL == refs[l] ) {
                                    err = MATIO_E_OUT_OF_MEMORY;
                                    break;
                                }
                            }

                            if ( !err ) {
                                H5G_info_t group_info = {0};
                                hsize_t num_refs;
                                H5Gget_info(*refs_id, &group_info);
                                num_refs = group_info.nlinks;
                                for ( k = 0; k < nelems; k++ ) {
                                    for ( l = 0; l < nfields; l++ ) {
                                        err = Mat_VarWriteRef(id, fields[k * nfields + l],
                                                              matvar->compression, refs_id,
                                                              refs[l] + k, &num_refs);
                                        if ( err )
                                            break;
                                    }
                                    if ( err )
                                        break;
                                }
                            }

                            if ( !err ) {
                                if ( NULL != max_dims ) {
                                    plist = H5Pcreate(H5P_DATASET_CREATE);
                                    if ( MAX_RANK >= matvar->rank ) {
                                        hsize_t chunk_dims[MAX_RANK];
                                        Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
                                        H5Pset_chunk(plist, matvar->rank, chunk_dims);
                                    } else {
                                        hsize_t *chunk_dims =
                                            (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
                                        if ( NULL != chunk_dims ) {
                                            Mat_H5GetChunkSize(matvar->rank, dims, chunk_dims);
                                            H5Pset_chunk(plist, matvar->rank, chunk_dims);
                                            free(chunk_dims);
                                        } else {
                                            H5Pclose(plist);
                                            plist = H5P_DEFAULT;
                                            err = MATIO_E_OUT_OF_MEMORY;
                                        }
                                    }
                                } else {
                                    plist = H5P_DEFAULT;
                                }
                            }

                            if ( !err ) {
                                hid_t mspace_id = H5Screate_simple(matvar->rank, dims, max_dims);
                                for ( l = 0; l < nfields; l++ ) {
                                    hid_t dset_id = H5Dcreate(
                                        struct_id, matvar->internal->fieldnames[l], H5T_STD_REF_OBJ,
                                        mspace_id, H5P_DEFAULT, plist, H5P_DEFAULT);
                                    err = Mat_H5WriteData(dset_id, H5T_STD_REF_OBJ, H5S_ALL,
                                                          H5S_ALL, 0, refs[l]);
                                    H5Dclose(dset_id);
                                    if ( err )
                                        break;
                                }
                                H5Sclose(mspace_id);
                            }
                            for ( l = 0; l < nfields; l++ )
                                free(refs[l]);
                            free(refs);
                        } else {
                            err = MATIO_E_OUT_OF_MEMORY;
                        }
                        if ( H5P_DEFAULT != plist )
                            H5Pclose(plist);
                    } else {
                        err = MATIO_E_OUTPUT_BAD_DATA;
                    }
                }
            }
            H5Gclose(struct_id);
        }
    }

    return err;
}

static int
Mat_VarWriteAppendStruct73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                           hsize_t *dims, int dim)
{
    int err = MATIO_E_NO_ERROR;
    hsize_t nelems = 1;

    {
        int k;
        for ( k = 0; k < matvar->rank; k++ ) {
            nelems *= dims[k];
        }
    }

    if ( 0 != nelems && NULL != matvar->data ) {
        const int struct_link = Mat_H5CheckHardLink(id, name);
        if ( 0 > struct_link ) {
            /* Do not append to a structure of another file */
            err = MATIO_E_FILE_FORMAT_VIOLATION;
        } else if ( 0 < struct_link ) {
            hobj_ref_t **refs;
            hsize_t nfields = matvar->internal->num_fields;
            matvar_t **fields = (matvar_t **)matvar->data;

            if ( *refs_id <= -1 )
                return MATIO_E_OUTPUT_BAD_DATA;

            refs = (hobj_ref_t **)calloc((size_t)nfields, sizeof(*refs));
            if ( NULL != refs ) {
                hsize_t l;
                for ( l = 0; l < nfields; l++ ) {
                    refs[l] = (hobj_ref_t *)calloc((size_t)nelems, sizeof(*refs[l]));
                    if ( NULL == refs[l] ) {
                        err = MATIO_E_OUT_OF_MEMORY;
                        break;
                    }
                }

                if ( !err ) {
                    hsize_t k;
                    H5G_info_t group_info = {0};
                    hsize_t num_refs;
                    H5Gget_info(*refs_id, &group_info);
                    num_refs = group_info.nlinks;
                    for ( k = 0; k < nelems; k++ ) {
                        for ( l = 0; l < nfields; l++ ) {
                            err = Mat_VarWriteRef(id, fields[k * nfields + l], matvar->compression,
                                                  refs_id, refs[l] + k, &num_refs);
                            if ( err )
                                break;
                        }
                        if ( err )
                            break;
                    }
                }

                if ( !err ) {
                    hid_t struct_id = H5Gopen(id, name, H5P_DEFAULT);
                    if ( struct_id < 0 ) {
                        err = MATIO_E_GENERIC_READ_ERROR;
                    } else {
                        for ( l = 0; l < nfields; l++ ) {
                            err = Mat_H5WriteAppendData(struct_id, H5T_STD_REF_OBJ, matvar->rank,
                                                        matvar->internal->fieldnames[l],
                                                        matvar->dims, dims, dim, 0, refs[l]);
                            if ( err )
                                break;
                        }
                        H5Gclose(struct_id);
                    }
                }
                for ( l = 0; l < nfields; l++ )
                    free(refs[l]);
                free(refs);
            }
        } else {
            /* Create with unlimited number of dimensions */
            if ( MAX_RANK >= matvar->rank ) {
                hsize_t max_dims[MAX_RANK];
                int k;
                for ( k = 0; k < matvar->rank; k++ ) {
                    max_dims[k] = H5S_UNLIMITED;
                }
                err = Mat_VarWriteStruct73(id, matvar, name, refs_id, dims, max_dims);
            } else {
                hsize_t *max_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
                if ( NULL != max_dims ) {
                    int k;
                    for ( k = 0; k < matvar->rank; k++ ) {
                        max_dims[k] = H5S_UNLIMITED;
                    }
                    err = Mat_VarWriteStruct73(id, matvar, name, refs_id, dims, max_dims);
                    free(max_dims);
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                }
            }
        }
    }

    return err;
}

static int
Mat_VarWriteNext73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id)
{
    int err;

    if ( NULL == matvar ) {
        size_t dims[2] = {0, 0};
        return Mat_WriteEmptyVariable73(id, name, 2, dims);
    }

    if ( MAX_RANK >= matvar->rank ) {
        hsize_t perm_dims[MAX_RANK];
        err = Mat_VarWriteNextType73(id, matvar, name, refs_id, perm_dims);
    } else {
        hsize_t *perm_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
        if ( NULL != perm_dims ) {
            err = Mat_VarWriteNextType73(id, matvar, name, refs_id, perm_dims);
            free(perm_dims);
        } else {
            err = MATIO_E_OUT_OF_MEMORY;
        }
    }

    return err;
}

static int
Mat_VarWriteAppendNext73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id, int dim)
{
    int err;

    if ( MAX_RANK >= matvar->rank ) {
        hsize_t perm_dims[MAX_RANK];
        err = Mat_VarWriteAppendNextType73(id, matvar, name, refs_id, perm_dims, dim);
    } else {
        hsize_t *perm_dims = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
        if ( NULL != perm_dims ) {
            err = Mat_VarWriteAppendNextType73(id, matvar, name, refs_id, perm_dims, dim);
            free(perm_dims);
        } else {
            err = MATIO_E_OUT_OF_MEMORY;
        }
    }

    return err;
}

static int
Mat_VarWriteNextType73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id, hsize_t *dims)
{
    int err, k;

    /* Permute dimensions */
    for ( k = 0; k < matvar->rank; k++ ) {
        dims[k] = matvar->dims[matvar->rank - k - 1];
    }

    if ( matvar->isLogical && matvar->class_type != MAT_C_SPARSE ) {
        err = Mat_VarWriteLogical73(id, matvar, name, dims);
    } else {
        switch ( matvar->class_type ) {
            case MAT_C_DOUBLE:
            case MAT_C_SINGLE:
            case MAT_C_INT64:
            case MAT_C_UINT64:
            case MAT_C_INT32:
            case MAT_C_UINT32:
            case MAT_C_INT16:
            case MAT_C_UINT16:
            case MAT_C_INT8:
            case MAT_C_UINT8:
                err = Mat_VarWriteNumeric73(id, matvar, name, dims, NULL);
                break;
            case MAT_C_CHAR:
                err = Mat_VarWriteChar73(id, matvar, name, dims);
                break;
            case MAT_C_STRUCT:
                err = Mat_VarWriteStruct73(id, matvar, name, refs_id, dims, NULL);
                break;
            case MAT_C_CELL:
                err = Mat_VarWriteCell73(id, matvar, name, refs_id, dims);
                break;
            case MAT_C_SPARSE:
                err = Mat_VarWriteSparse73(id, matvar, name);
                break;
            case MAT_C_EMPTY:
            case MAT_C_OBJECT:
            case MAT_C_OPAQUE:
                err = Mat_WriteEmptyVariable73(id, name, matvar->rank, matvar->dims);
                break;
            case MAT_C_FUNCTION:
                err = MATIO_E_OPERATION_NOT_SUPPORTED;
                break;
            default:
                err = MATIO_E_OUTPUT_BAD_DATA;
                break;
        }
    }

    return err;
}

static int
Mat_VarWriteAppendNextType73(hid_t id, matvar_t *matvar, const char *name, hid_t *refs_id,
                             hsize_t *dims, int dim)
{
    int err, k;

    /* Permute dimensions */
    for ( k = 0; k < matvar->rank; k++ ) {
        dims[k] = matvar->dims[matvar->rank - k - 1];
    }

    if ( !matvar->isLogical ) {
        switch ( matvar->class_type ) {
            case MAT_C_DOUBLE:
            case MAT_C_SINGLE:
            case MAT_C_INT64:
            case MAT_C_UINT64:
            case MAT_C_INT32:
            case MAT_C_UINT32:
            case MAT_C_INT16:
            case MAT_C_UINT16:
            case MAT_C_INT8:
            case MAT_C_UINT8:
                err = Mat_VarWriteAppendNumeric73(id, matvar, name, dims, dim);
                break;
            case MAT_C_STRUCT:
                err = Mat_VarWriteAppendStruct73(id, matvar, name, refs_id, dims, dim);
                break;
            case MAT_C_EMPTY:
            case MAT_C_CHAR:
            case MAT_C_CELL:
            case MAT_C_SPARSE:
            case MAT_C_FUNCTION:
            case MAT_C_OBJECT:
            case MAT_C_OPAQUE:
                err = Mat_VarWriteNextType73(id, matvar, name, refs_id, dims);
                break;
            default:
                err = MATIO_E_OUTPUT_BAD_DATA;
                break;
        }
    } else {
        err = MATIO_E_OPERATION_NOT_SUPPORTED;
    }

    return err;
}

/** @if mat_devman
 * @brief Creates a new Matlab MAT version 7.3 file
 *
 * Tries to create a new Matlab MAT file with the given name and optional
 * header string.  If no header string is given, the default string
 * is used containing the software, version, and date in it.  If a header
 * string is given, at most the first 116 characters is written to the file.
 * The given header string need not be the full 116 characters, but MUST be
 * NULL terminated.
 * @ingroup mat_internal
 * @param matname Name of MAT file to create
 * @param hdr_str Optional header string, NULL to use default
 * @return A pointer to the MAT file or NULL if it failed.  This is not a
 * simple FILE * and should not be used as one.
 * @endif
 */
mat_t *
Mat_Create73(const char *matname, const char *hdr_str)
{
    FILE *fp = NULL;
    mat_int16_t endian = 0, version;
    mat_t *mat = NULL;
    size_t err;
    time_t t;
    hid_t plist_id, fid, plist_ap;

    plist_id = H5Pcreate(H5P_FILE_CREATE);
    H5Pset_userblock(plist_id, 512);
    plist_ap = H5Pcreate(H5P_FILE_ACCESS);
#if H5_VERSION_GE(1, 10, 2)
    H5Pset_libver_bounds(plist_ap, H5F_LIBVER_EARLIEST, H5F_LIBVER_V18);
#endif
    H5Pset_meta_block_size(plist_ap, META_BLOCK_SIZE);
    fid = H5Fcreate(matname, H5F_ACC_TRUNC, plist_id, plist_ap);
    H5Fclose(fid);
    H5Pclose(plist_id);

#if defined(_WIN32) && H5_VERSION_GE(1, 10, 6)
    {
        wchar_t *wname = utf82u(matname);
        if ( NULL != wname ) {
            fp = _wfopen(wname, L"r+b");
            free(wname);
        }
    }
#else
    fp = fopen(matname, "r+b");
#endif
    if ( !fp ) {
        H5Pclose(plist_ap);
        return NULL;
    }

    (void)fseeko(fp, 0, SEEK_SET);

    mat = (mat_t *)malloc(sizeof(*mat));
    if ( mat == NULL ) {
        fclose(fp);
        H5Pclose(plist_ap);
        return NULL;
    }

    mat->memfile = NULL;
    mat->fp = NULL;
    mat->header = NULL;
    mat->subsys_offset = NULL;
    mat->filename = NULL;
    mat->version = 0;
    mat->byteswap = 0;
    mat->mode = 0;
    mat->bof = 128;
    mat->next_index = 0;
    mat->num_datasets = 0;
    mat->refs_id = -1;
    mat->ref_depth = 0;
    mat->dir = NULL;
#if defined(MCOS) && MCOS
    mat->mcos = NULL;
#endif

    t = time(NULL);
    mat->filename = strdup(matname);
    mat->mode = MAT_ACC_RDWR;
    mat->byteswap = 0;
    mat->header = (char *)malloc(128 * sizeof(char));
    mat->subsys_offset = (char *)malloc(8 * sizeof(char));
    if ( NULL == mat->filename || NULL == mat->header || NULL == mat->subsys_offset ) {
        fclose(fp);
        H5Pclose(plist_ap);
        Mat_Close(mat);
        return NULL;
    }
    memset(mat->header, ' ', 128);
    if ( hdr_str == NULL ) {
        err = mat_snprintf(mat->header, 116,
                           "MATLAB 7.3 MAT-file, Platform: %s, "
                           "Created by: libmatio v%d.%d.%d on %s HDF5 schema 0.5",
                           MATIO_PLATFORM, MATIO_MAJOR_VERSION, MATIO_MINOR_VERSION,
                           MATIO_RELEASE_LEVEL, ctime(&t));
    } else {
        err = mat_snprintf(mat->header, 116, "%s", hdr_str);
    }
    if ( err >= 116 )
        mat->header[115] = '\0'; /* Just to make sure it's NULL terminated */
    memset(mat->subsys_offset, ' ', 8);
    mat->version = 0x0200;
    endian = 0x4d49;

    version = 0x0200;

    fwrite(mat->header, 1, 116, fp);
    fwrite(mat->subsys_offset, 1, 8, fp);
    fwrite(&version, 2, 1, fp);
    fwrite(&endian, 2, 1, fp);

    fclose(fp);

    fid = H5Fopen(matname, H5F_ACC_RDWR, plist_ap);
    H5Pclose(plist_ap);
    if ( fid < 0 ) {
        Mat_Close(mat);
        return NULL;
    }

    mat->fp = malloc(sizeof(hid_t));
    if ( NULL == mat->fp ) {
        H5Fclose(fid);
        Mat_Close(mat);
        return NULL;
    }
    *(hid_t *)mat->fp = fid;

    return mat;
}

/** @if mat_devman
 * @brief Closes a MAT file
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @retval 0 on success
 * @endif
 */
int
Mat_Close73(mat_t *mat)
{
    int err = MATIO_E_NO_ERROR;
    if ( mat->refs_id >= 0 )
        H5Gclose(mat->refs_id);
    if ( H5Fclose(*(hid_t *)mat->fp) < 0 )
        err = MATIO_E_FILESYSTEM_ERROR_ON_CLOSE;
    free(mat->fp);
    mat->fp = NULL;
    return err;
}

/** @if mat_devman
 * @brief Reads the MAT variable identified by matvar
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar MAT variable pointer
 * @retval 0 on success
 * @endif
 */
int
Mat_VarRead73(mat_t *mat, matvar_t *matvar)
{
    int err;
    hid_t dset_id;

    if ( NULL == mat || NULL == matvar )
        return MATIO_E_BAD_ARGUMENT;
    else if ( Mat_H5ReopenId(mat, matvar) < 0 )
        return MATIO_E_FAIL_TO_IDENTIFY;

    err = Mat_H5RejectExternalStorage(matvar->internal->id);
    if ( err ) {
        return err;
    }

    if ( mat->ref_depth >= MAX_REF_DEPTH ) {
        Mat_Critical("Exceeded maximum reference recursion depth");
        return MATIO_E_FILE_FORMAT_VIOLATION;
    }
    mat->ref_depth++;

    switch ( matvar->class_type ) {
        case MAT_C_DOUBLE:
        case MAT_C_SINGLE:
        case MAT_C_INT64:
        case MAT_C_UINT64:
        case MAT_C_INT32:
        case MAT_C_UINT32:
        case MAT_C_INT16:
        case MAT_C_UINT16:
        case MAT_C_INT8:
        case MAT_C_UINT8: {
            size_t nelems = 1;
            matvar->data_size = (int)Mat_SizeOfClass(matvar->class_type);
            err = Mat_MulDims(matvar, &nelems);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }
            err = Mul(&matvar->nbytes, nelems, matvar->data_size);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }

            if ( nelems < 1 )
                break;

            dset_id = matvar->internal->id;
            H5Iinc_ref(dset_id);

            if ( !matvar->isComplex ) {
                matvar->data = calloc(matvar->nbytes, 1);
            } else {
                matvar->data = ComplexCalloc(matvar->nbytes);
            }
            if ( NULL != matvar->data ) {
                hid_t mem_space_id = Mat_dims_to_space(matvar->rank, matvar->dims);
                err = Mat_H5ReadData(dset_id, ClassType2H5T(matvar->class_type), mem_space_id,
                                     H5S_ALL, matvar->isComplex, matvar->data);
                H5Sclose(mem_space_id);
                if ( err ) {
                    if ( !matvar->isComplex ) {
                        free(matvar->data);
                    } else {
                        ComplexFree((mat_complex_split_t *)matvar->data);
                    }
                    matvar->data = NULL;
                }
            }
            H5Dclose(dset_id);
            break;
        }
        case MAT_C_CHAR: {
            size_t nelems = 1;
            matvar->data_size = (int)Mat_SizeOf(matvar->data_type);
            err = Mat_MulDims(matvar, &nelems);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }
            err = Mul(&matvar->nbytes, nelems, matvar->data_size);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }

            dset_id = matvar->internal->id;
            H5Iinc_ref(dset_id);

            if ( matvar->nbytes > 0 ) {
                hid_t char_type_id = H5Dget_type(dset_id);
                err = Mat_H5ValidateDatatype(char_type_id);
                H5Tclose(char_type_id);
                if ( err ) {
                    H5Dclose(dset_id);
                    break;
                }
                matvar->data = calloc(matvar->nbytes, 1);
                if ( NULL != matvar->data ) {
                    hid_t mem_space_id = Mat_dims_to_space(matvar->rank, matvar->dims);
                    herr_t herr = H5Dread(dset_id, DataType2H5T(matvar->data_type), mem_space_id,
                                          H5S_ALL, H5P_DEFAULT, matvar->data);
                    H5Sclose(mem_space_id);
                    if ( herr < 0 ) {
                        free(matvar->data);
                        matvar->data = NULL;
                        err = MATIO_E_GENERIC_READ_ERROR;
                    }
                } else {
                    err = MATIO_E_OUT_OF_MEMORY;
                }
            }
            H5Dclose(dset_id);
            break;
        }
        case MAT_C_STRUCT: {
            matvar_t **fields;
            size_t i, nelems_x_nfields, nelems = 1;

            if ( !matvar->internal->num_fields || NULL == matvar->data )
                break;

            err = Mat_MulDims(matvar, &nelems);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }
            err = Mul(&nelems_x_nfields, nelems, matvar->internal->num_fields);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                goto done;
            }

            fields = (matvar_t **)matvar->data;
            for ( i = 0; i < nelems_x_nfields; i++ ) {
                err = Mat_VarRead73(mat, fields[i]);
                if ( err ) {
                    break;
                }
            }
            break;
        }
        case MAT_C_CELL: {
            matvar_t **cells;
            size_t i, nelems;

            if ( NULL == matvar->data ) {
                Mat_Critical("Data is NULL for cell array %s", matvar->name);
                err = MATIO_E_FILE_FORMAT_VIOLATION;
                break;
            }
            nelems = matvar->nbytes / matvar->data_size;
            cells = (matvar_t **)matvar->data;
            for ( i = 0; i < nelems; i++ ) {
                if ( NULL != cells[i] ) {
                    if ( MAT_C_OPAQUE == cells[i]->class_type ) {
                        /* Read full variable data for opaque objects */
                        err = Mat_VarRead73(mat, cells[i]);
                    } else {
                        err = Mat_H5ReadNextReferenceData(cells[i], mat);
                    }
                }
                if ( err ) {
                    break;
                }
            }
            break;
        }
        case MAT_C_SPARSE: {
            hid_t sparse_dset_id;
            mat_sparse_t *sparse_data = (mat_sparse_t *)calloc(1, sizeof(*sparse_data));

            dset_id = matvar->internal->id;
            H5Iinc_ref(dset_id);

            if ( Mat_H5CheckSparseLinks(dset_id) ) {
                H5Gclose(dset_id);
                free(sparse_data);
                err = MATIO_E_FILE_FORMAT_VIOLATION;
                goto done;
            }

            if ( H5Lexists(dset_id, "ir", H5P_DEFAULT) ) {
                size_t *dims;
                hsize_t nelems;
                int rank;

                sparse_dset_id = H5Dopen(dset_id, "ir", H5P_DEFAULT);
                if ( sparse_dset_id < 0 ) {
                    H5Gclose(dset_id);
                    free(sparse_data);
                    err = MATIO_E_GENERIC_READ_ERROR;
                    goto done;
                }
                {
                    hid_t ir_type_id = H5Dget_type(sparse_dset_id);
                    int type_err = Mat_H5ValidateDatatype(ir_type_id);
                    H5Tclose(ir_type_id);
                    if ( !type_err )
                        type_err = Mat_H5RejectExternalStorage(sparse_dset_id);
                    if ( type_err ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data);
                        err = MATIO_E_FILE_FORMAT_VIOLATION;
                        goto done;
                    }
                }
                dims = Mat_H5ReadDims(sparse_dset_id, &nelems, &rank);
                if ( NULL != dims ) {
                    size_t nbytes = 0;
                    sparse_data->nir = (mat_uint32_t)dims[0];
                    free(dims);
                    if ( rank != 1 || (hsize_t)sparse_data->nir != nelems ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data);
                        err = MATIO_E_FILE_FORMAT_VIOLATION;
                        goto done;
                    }
                    err = Mul(&nbytes, sparse_data->nir, sizeof(mat_uint32_t));
                    if ( err ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data);
                        Mat_Critical("Integer multiplication overflow");
                        goto done;
                    }
                    sparse_data->ir = (mat_uint32_t *)calloc(nbytes, 1);
                    if ( sparse_data->ir != NULL ) {
                        hid_t mem_space_id = H5Screate_simple(1, &nelems, NULL);
                        herr_t herr = H5Dread(sparse_dset_id, H5T_NATIVE_UINT, mem_space_id,
                                              H5S_ALL, H5P_DEFAULT, sparse_data->ir);
                        H5Sclose(mem_space_id);
                        if ( herr < 0 ) {
                            err = MATIO_E_GENERIC_READ_ERROR;
                        }
                    } else {
                        err = MATIO_E_OUT_OF_MEMORY;
                    }
                } else {
                    err = MATIO_E_UNKNOWN_ERROR;
                }
                H5Dclose(sparse_dset_id);
                if ( err ) {
                    H5Gclose(dset_id);
                    free(sparse_data->ir);
                    free(sparse_data);
                    goto done;
                }
            }

            if ( H5Lexists(dset_id, "jc", H5P_DEFAULT) ) {
                size_t *dims;
                hsize_t nelems;
                int rank;

                sparse_dset_id = H5Dopen(dset_id, "jc", H5P_DEFAULT);
                if ( sparse_dset_id < 0 ) {
                    H5Gclose(dset_id);
                    free(sparse_data->ir);
                    free(sparse_data);
                    err = MATIO_E_GENERIC_READ_ERROR;
                    goto done;
                }
                {
                    hid_t jc_type_id = H5Dget_type(sparse_dset_id);
                    int type_err = Mat_H5ValidateDatatype(jc_type_id);
                    H5Tclose(jc_type_id);
                    if ( !type_err )
                        type_err = Mat_H5RejectExternalStorage(sparse_dset_id);
                    if ( type_err ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data->ir);
                        free(sparse_data);
                        err = MATIO_E_FILE_FORMAT_VIOLATION;
                        goto done;
                    }
                }
                dims = Mat_H5ReadDims(sparse_dset_id, &nelems, &rank);
                if ( NULL != dims ) {
                    size_t nbytes = 0;
                    sparse_data->njc = (mat_uint32_t)dims[0];
                    free(dims);
                    if ( rank != 1 || (hsize_t)sparse_data->njc != nelems ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data->ir);
                        free(sparse_data);
                        err = MATIO_E_FILE_FORMAT_VIOLATION;
                        goto done;
                    }
                    err = Mul(&nbytes, sparse_data->njc, sizeof(mat_uint32_t));
                    if ( err ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data);
                        Mat_Critical("Integer multiplication overflow");
                        goto done;
                    }
                    sparse_data->jc = (mat_uint32_t *)calloc(nbytes, 1);
                    if ( sparse_data->jc != NULL ) {
                        hid_t mem_space_id = H5Screate_simple(1, &nelems, NULL);
                        herr_t herr = H5Dread(sparse_dset_id, H5T_NATIVE_UINT, mem_space_id,
                                              H5S_ALL, H5P_DEFAULT, sparse_data->jc);
                        H5Sclose(mem_space_id);
                        if ( herr < 0 ) {
                            err = MATIO_E_GENERIC_READ_ERROR;
                        }
                    } else {
                        err = MATIO_E_OUT_OF_MEMORY;
                    }
                } else {
                    err = MATIO_E_UNKNOWN_ERROR;
                }
                H5Dclose(sparse_dset_id);
                if ( err ) {
                    H5Gclose(dset_id);
                    free(sparse_data->jc);
                    free(sparse_data->ir);
                    free(sparse_data);
                    goto done;
                }
            }

            if ( H5Lexists(dset_id, "data", H5P_DEFAULT) ) {
                size_t *dims;
                hsize_t nelems;
                int rank;

                sparse_dset_id = H5Dopen(dset_id, "data", H5P_DEFAULT);
                if ( sparse_dset_id < 0 ) {
                    H5Gclose(dset_id);
                    free(sparse_data->jc);
                    free(sparse_data->ir);
                    free(sparse_data);
                    err = MATIO_E_GENERIC_READ_ERROR;
                    goto done;
                }
                dims = Mat_H5ReadDims(sparse_dset_id, &nelems, &rank);
                if ( NULL != dims ) {
                    size_t ndata_bytes = 0;
                    sparse_data->nzmax = (mat_uint32_t)dims[0];
                    sparse_data->ndata = (mat_uint32_t)dims[0];
                    free(dims);
                    if ( rank != 1 || (hsize_t)sparse_data->nzmax != nelems ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data->jc);
                        free(sparse_data->ir);
                        free(sparse_data);
                        err = MATIO_E_FILE_FORMAT_VIOLATION;
                        goto done;
                    }
                    err = Mul(&ndata_bytes, sparse_data->nzmax, Mat_SizeOf(matvar->data_type));
                    if ( err ) {
                        H5Dclose(sparse_dset_id);
                        H5Gclose(dset_id);
                        free(sparse_data->jc);
                        free(sparse_data->ir);
                        free(sparse_data);
                        Mat_Critical("Integer multiplication overflow");
                        goto done;
                    }
                    matvar->data_size = sizeof(mat_sparse_t);
                    matvar->nbytes = matvar->data_size;
                    if ( !matvar->isComplex ) {
                        sparse_data->data = calloc(ndata_bytes, 1);
                    } else {
                        sparse_data->data = ComplexCalloc(ndata_bytes);
                    }
                    if ( NULL != sparse_data->data ) {
                        err =
                            Mat_H5ReadData(sparse_dset_id, DataType2H5T(matvar->data_type), H5S_ALL,
                                           H5S_ALL, matvar->isComplex, sparse_data->data);
                    } else {
                        err = MATIO_E_OUT_OF_MEMORY;
                    }
                }
                H5Dclose(sparse_dset_id);
            }
            H5Gclose(dset_id);
            matvar->data = sparse_data;
            break;
        }
        case MAT_C_EMPTY:
        case MAT_C_FUNCTION:
        case MAT_C_OBJECT:
            break;
        case MAT_C_OPAQUE: {
            /* Read MCOS opaque data: the dataset contains uint32 reference values */
            hid_t opaque_id = matvar->internal->id;
            if ( opaque_id > 0 ) {
                hid_t dtype_id = H5Dget_type(opaque_id);
                H5T_class_t type_class = H5T_NO_CLASS;
                int type_err = MATIO_E_FILE_FORMAT_VIOLATION;
                if ( dtype_id >= 0 ) {
                    type_class = H5Tget_class(dtype_id);
                    type_err = Mat_H5ValidateDatatype(dtype_id);
                    H5Tclose(dtype_id);
                }
                if ( type_class == H5T_INTEGER && MATIO_E_NO_ERROR == type_err ) {
                    /* Largest representable element count for an hsize_t,
                     * used to guard the dimension product below. */
                    const hsize_t HSIZE_MAX = (hsize_t)(-1);
                    hsize_t nelems = 0;
                    int k;
                    int nelems_valid = 0;
                    hid_t space_id = H5Dget_space(opaque_id);
                    if ( space_id >= 0 ) {
                        int ndims = H5Sget_simple_extent_ndims(space_id);
                        if ( ndims > 0 ) {
                            hsize_t *h5dims = (hsize_t *)malloc((size_t)ndims * sizeof(hsize_t));
                            if ( h5dims != NULL ) {
                                if ( H5Sget_simple_extent_dims(space_id, h5dims, NULL) >= 0 ) {
                                    nelems = 1;
                                    for ( k = 0; k < ndims; k++ ) {
                                        if ( h5dims[k] > 0 && nelems > (HSIZE_MAX / h5dims[k]) ) {
                                            nelems = 0;
                                            break;
                                        }
                                        nelems *= h5dims[k];
                                    }
                                    nelems_valid = 1;
                                }
                                free(h5dims);
                            }
                        }
                        H5Sclose(space_id);
                    }
                    if ( !nelems_valid )
                        nelems = 0;
                    if ( nelems > 0 ) {
                        /* Size the buffer with a checked multiply so it matches
                         * the element count passed to H5Screate_simple below.
                         * Zero-initialize so that a short or failed H5Dread can
                         * never expose uninitialized bytes to the metadata parser. */
                        size_t meta_size = 0;
                        mat_uint32_t *meta = NULL;
                        if ( (hsize_t)(size_t)nelems == nelems &&
                             MATIO_E_NO_ERROR ==
                                 Mul(&meta_size, (size_t)nelems, sizeof(mat_uint32_t)) ) {
                            meta = (mat_uint32_t *)calloc(1, meta_size);
                        }
                        if ( meta != NULL ) {
                            hid_t mem_space_id = H5Screate_simple(1, &nelems, NULL);
                            herr_t herr = H5Dread(opaque_id, H5T_NATIVE_UINT32, mem_space_id,
                                                  H5S_ALL, H5P_DEFAULT, meta);
                            H5Sclose(mem_space_id);
                            if ( herr >= 0 ) {
#if defined(MCOS) && MCOS
                                (void)ParseOpaqueMetadata(meta, (size_t)nelems, matvar);
#endif
                            }
                            free(meta);
                        }
                    }
                }
            }

            /* Try to resolve MCOS object from subsystem */
#if defined(MCOS) && MCOS
            if ( matvar->internal->type_name != NULL &&
                 strcmp(matvar->internal->type_name, "MCOS") == 0 &&
                 matvar->internal->num_objects > 0 && matvar->internal->object_ids != NULL ) {
                err = Mat_MCOS_Read73(mat, matvar);
            }
#endif
            break;
        }
        default:
            err = MATIO_E_FAIL_TO_IDENTIFY;
            break;
    }
done:
    mat->ref_depth--;
    if ( MATIO_E_NO_ERROR == err && mat->ref_depth > 0 ) /* nested variable */
        Mat_H5ReleaseId(matvar);
    return err;
}

/** @if mat_devman
 * @brief Reads a slab of data from the mat variable @c matvar
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar pointer to the mat variable
 * @param data pointer to store the read data in (must be of size
 *        edge[0]*...edge[rank-1]*Mat_SizeOfClass(matvar->class_type))
 * @param start index to start reading data in each dimension
 * @param stride write data every @c stride elements in each dimension
 * @param edge number of elements to read in each dimension
 * @retval 0 on success
 * @endif
 */
int
Mat_VarReadData73(mat_t *mat, matvar_t *matvar, void *data, const int *start, const int *stride,
                  const int *edge)
{
    int err, k;
    hid_t dset_id, dset_space, mem_space;
    hsize_t *dset_start_stride_edge;
    hsize_t *dset_start, *dset_stride, *dset_edge;

    if ( NULL == mat || NULL == matvar || NULL == data || NULL == start || NULL == stride ||
         NULL == edge )
        return MATIO_E_BAD_ARGUMENT;
    else if ( Mat_H5ReopenId(mat, matvar) < 0 )
        return MATIO_E_FAIL_TO_IDENTIFY;

    err = Mat_H5RejectExternalStorage(matvar->internal->id);
    if ( err ) {
        return err;
    }

    dset_start_stride_edge = (hsize_t *)malloc(matvar->rank * 3 * sizeof(hsize_t));
    if ( NULL == dset_start_stride_edge ) {
        return MATIO_E_OUT_OF_MEMORY;
    }
    dset_start = &dset_start_stride_edge[0];
    dset_stride = &dset_start_stride_edge[matvar->rank];
    dset_edge = &dset_start_stride_edge[2 * matvar->rank];

    for ( k = 0; k < matvar->rank; k++ ) {
        dset_start[k] = start[matvar->rank - k - 1];
        dset_stride[k] = stride[matvar->rank - k - 1];
        dset_edge[k] = edge[matvar->rank - k - 1];
    }
    mem_space = H5Screate_simple(matvar->rank, dset_edge, NULL);

    switch ( matvar->class_type ) {
        case MAT_C_DOUBLE:
        case MAT_C_SINGLE:
        case MAT_C_INT64:
        case MAT_C_UINT64:
        case MAT_C_INT32:
        case MAT_C_UINT32:
        case MAT_C_INT16:
        case MAT_C_UINT16:
        case MAT_C_INT8:
        case MAT_C_UINT8:
            dset_id = matvar->internal->id;
            H5Iinc_ref(dset_id);

            dset_space = H5Dget_space(dset_id);
            H5Sselect_hyperslab(dset_space, H5S_SELECT_SET, dset_start, dset_stride, dset_edge,
                                NULL);
            err = Mat_H5ZeroData(ClassType2H5T(matvar->class_type), mem_space, matvar->isComplex,
                                 data);
            if ( !err )
                err = Mat_H5ReadData(dset_id, ClassType2H5T(matvar->class_type), mem_space,
                                     dset_space, matvar->isComplex, data);
            H5Sclose(dset_space);
            H5Dclose(dset_id);
            break;
        default:
            err = MATIO_E_FAIL_TO_IDENTIFY;
            break;
    }
    H5Sclose(mem_space);
    free(dset_start_stride_edge);

    return err;
}

/** @if mat_devman
 * @brief Reads a subset of a MAT variable using a 1-D indexing
 *
 * Reads data from a MAT variable using a linear (1-D) indexing mode. The
 * variable must have been read by Mat_VarReadInfo.
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar pointer to the mat variable
 * @param data pointer to store the read data in (must be of size
 *        edge*Mat_SizeOfClass(matvar->class_type))
 * @param start starting index
 * @param stride stride of data
 * @param edge number of elements to read
 * @retval 0 on success
 * @endif
 */
int
Mat_VarReadDataLinear73(mat_t *mat, matvar_t *matvar, void *data, int start, int stride, int edge)
{
    int err = MATIO_E_NO_ERROR, k;
    hid_t dset_id, dset_space, mem_space;
    hsize_t *points, dset_edge, *dimp;

    if ( NULL == mat || NULL == matvar || NULL == data )
        return MATIO_E_BAD_ARGUMENT;
    else if ( Mat_H5ReopenId(mat, matvar) < 0 )
        return MATIO_E_FAIL_TO_IDENTIFY;

    if ( edge <= 0 || stride <= 0 || start < 0 )
        return MATIO_E_BAD_ARGUMENT;

    {
        size_t nelems = 1;
        if ( Mat_MulDims(matvar, &nelems) )
            return MATIO_E_FILE_FORMAT_VIOLATION;
        if ( (size_t)stride * (size_t)(edge - 1) + (size_t)start + 1 > nelems )
            return MATIO_E_BAD_ARGUMENT;
    }

    dset_edge = edge;
    mem_space = H5Screate_simple(1, &dset_edge, NULL);

    switch ( matvar->class_type ) {
        case MAT_C_DOUBLE:
        case MAT_C_SINGLE:
        case MAT_C_INT64:
        case MAT_C_UINT64:
        case MAT_C_INT32:
        case MAT_C_UINT32:
        case MAT_C_INT16:
        case MAT_C_UINT16:
        case MAT_C_INT8:
        case MAT_C_UINT8:
            points = (hsize_t *)malloc(matvar->rank * (size_t)dset_edge * sizeof(*points));
            if ( NULL == points ) {
                err = MATIO_E_OUT_OF_MEMORY;
                break;
            }
            dimp = (hsize_t *)malloc(matvar->rank * sizeof(hsize_t));
            if ( NULL == dimp ) {
                err = MATIO_E_OUT_OF_MEMORY;
                free(points);
                break;
            }
            dimp[0] = 1;
            for ( k = 1; k < matvar->rank; k++ ) {
                if ( matvar->dims[k - 1] == 0 ) {
                    err = MATIO_E_FILE_FORMAT_VIOLATION;
                    free(points);
                    free(dimp);
                    break;
                }
                dimp[k] = dimp[k - 1] * matvar->dims[k - 1];
            }
            if ( err ) {
                break;
            }
            for ( k = 0; k < edge; k++ ) {
                size_t l, coord;
                coord = (size_t)(start + k * stride);
                for ( l = matvar->rank; l--; ) {
                    size_t idx = (size_t)(coord / dimp[l]);
                    points[matvar->rank * (k + 1) - 1 - l] = idx;
                    coord -= idx * (size_t)dimp[l];
                }
            }
            free(dimp);

            dset_id = matvar->internal->id;
            H5Iinc_ref(dset_id);

            dset_space = H5Dget_space(dset_id);
            H5Sselect_elements(dset_space, H5S_SELECT_SET, (size_t)dset_edge, points);
            free(points);
            err = Mat_H5ZeroData(ClassType2H5T(matvar->class_type), mem_space, matvar->isComplex,
                                 data);
            if ( !err )
                err = Mat_H5ReadData(dset_id, ClassType2H5T(matvar->class_type), mem_space,
                                     dset_space, matvar->isComplex, data);
            H5Sclose(dset_space);
            H5Dclose(dset_id);
            break;
        default:
            err = MATIO_E_FAIL_TO_IDENTIFY;
            break;
    }
    H5Sclose(mem_space);

    return err;
}

/** @brief Read a matvar_t from an HDF5 object reference
 *
 * This function dereferences the given HDF5 object reference, reads
 * the metadata and data, and returns a fully populated matvar_t.
 * It is used by the MCOS subsystem parser to read individual cells
 * of the FileWrapper__ cell array from v7.3 files.
 *
 * @param mat        MAT file pointer
 * @param container_id  HDF5 object ID that contains the reference
 * @param ref        The object reference to dereference
 * @return pointer to the newly allocated matvar_t, or NULL on error
 */
matvar_t *
Mat_VarReadFromH5Ref(mat_t *mat, hid_t container_id, hobj_ref_t ref)
{
    int err;
    hid_t ref_id;
    matvar_t *matvar;

    if ( mat == NULL || container_id < 0 )
        return NULL;

    ref_id = H5RDEREFERENCE(container_id, H5R_OBJECT, &ref);
    if ( ref_id < 0 )
        return NULL;

    matvar = Mat_VarCalloc();
    if ( matvar == NULL ) {
        H5Dclose(ref_id);
        return NULL;
    }

    matvar->internal->hdf5_ref = ref;
    matvar->internal->id = ref_id;

    err = Mat_H5ReadNextReferenceInfo(ref_id, matvar, mat);
    if ( err ) {
        Mat_VarFree(matvar);
        return NULL;
    }

    err = Mat_H5ReadNextReferenceData(matvar, mat);
    if ( err ) {
        Mat_VarFree(matvar);
        return NULL;
    }

    return matvar;
}

/** @if mat_devman
 * @brief Reads the header information for the next MAT variable
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param pred User callback function
 * @param user_data User data to be passed to the callback function
 * @return pointer to the MAT variable or NULL
 * @endif
 */
matvar_t *
Mat_VarReadNextInfo73(mat_t *mat, mat_iter_pred_t pred, const void *user_data)
{
    hid_t id;
    hsize_t idx;
    herr_t herr;
    struct ReadNextIterData iter_data;

    if ( mat == NULL )
        return NULL;

    if ( mat->next_index >= mat->num_datasets )
        return NULL;

    id = *(hid_t *)mat->fp;
    idx = (hsize_t)mat->next_index;
    iter_data.mat = mat;
    iter_data.matvar = NULL;
    iter_data.pred = pred;
    iter_data.pred_user_data = user_data;
    herr = H5Literate(id, H5_INDEX_NAME, H5_ITER_NATIVE, &idx, Mat_VarReadNextInfoIterate,
                      (void *)&iter_data);
    if ( herr >= 0 )
        mat->next_index = (size_t)idx;
    return iter_data.matvar;
}

/* The groups MATLAB writes next to the variables. A variable of its own can have
 * a name starting with '#', so the names are checked one by one. */
static int
Mat_IsInternalGroup73(const char *name)
{
    return 0 == strcmp(name, "#refs#") || 0 == strcmp(name, "#subsystem#") ||
           0 == strcmp(name, "#sigstream#");
}

static herr_t
Mat_VarReadNextInfoIterate(hid_t id, const char *name, const H5L_info_t *info, void *op_data)
{
    mat_t *mat;
    herr_t herr;
    H5O_INFO_T object_info;
    struct ReadNextIterData *iter_data;

    iter_data = (struct ReadNextIterData *)op_data;

    /* Check that this is not one of the internal groups such as /#refs# */
    if ( Mat_IsInternalGroup73(name) )
        return 0;
    if ( (NULL != iter_data) && (NULL != iter_data->pred) &&
         0 == iter_data->pred(name, iter_data->pred_user_data) ) /* do we need to skip it? */
        return 0;

    /* Follow only hard links: external links, and soft links that can chain to
     * external links, resolve to objects in other files */
    if ( info->type != H5L_TYPE_HARD )
        return 0;

    object_info.type = H5O_TYPE_UNKNOWN;
    herr = H5OGET_INFO_BY_NAME(id, name, &object_info, H5P_DEFAULT);
    if ( herr < 0 )
        return -1;
    if ( H5O_TYPE_DATASET != object_info.type && H5O_TYPE_GROUP != object_info.type )
        return 0;

    if ( NULL == iter_data )
        return -1;
    mat = iter_data->mat;

    switch ( object_info.type ) {
        case H5O_TYPE_DATASET: {
            int err;
            hid_t dset_id;
            matvar_t *matvar = Mat_VarCalloc();
            if ( NULL == matvar )
                return -1;

            matvar->name = strdup(name);
            if ( NULL == matvar->name ) {
                Mat_VarFree(matvar);
                return -1;
            }

            dset_id = H5Dopen(id, name, H5P_DEFAULT);
            if ( dset_id < 0 ) {
                Mat_VarFree(matvar);
                return 0;
            }
            err = Mat_H5ReadDatasetInfo(mat, matvar, dset_id);
            if ( matvar->internal->id != dset_id ) {
                /* Close dataset and increment count */
                H5Dclose(dset_id);
            }
            if ( err ) {
                Mat_VarFree(matvar);
                return 0;
            }
            iter_data->matvar = matvar;
            break;
        }
        case H5O_TYPE_GROUP: {
            int err;
            hid_t dset_id;
            matvar_t *matvar = Mat_VarCalloc();
            if ( NULL == matvar )
                return -1;

            matvar->name = strdup(name);
            if ( NULL == matvar->name ) {
                Mat_VarFree(matvar);
                return -1;
            }

            dset_id = H5Gopen(id, name, H5P_DEFAULT);
            if ( dset_id < 0 ) {
                Mat_VarFree(matvar);
                return 0;
            }
            err = Mat_H5ReadGroupInfo(mat, matvar, dset_id);
            if ( err ) {
                Mat_VarFree(matvar);
                return 0;
            }
            iter_data->matvar = matvar;
            break;
        }
        default:
            break;
    }

    return 1;
}

/* Objects and function handles have no MAT7.3 writer, also not inside structs or cells */
static int
Mat_VarHasUnsupported73(const matvar_t *matvar)
{
    size_t i, n;
    matvar_t **v;

    if ( NULL == matvar )
        return 0;
    switch ( matvar->class_type ) {
        case MAT_C_OBJECT:
        case MAT_C_OPAQUE: {
            /* Empty objects are written as [] */
            size_t nelems = 1;
            return Mat_MulDims(matvar, &nelems) == 0 && nelems > 0;
        }
        case MAT_C_FUNCTION:
            return 1;
        case MAT_C_STRUCT:
        case MAT_C_CELL:
            if ( NULL == matvar->data || 0 == matvar->data_size )
                return 0;
            v = (matvar_t **)matvar->data;
            n = matvar->nbytes / matvar->data_size;
            for ( i = 0; i < n; i++ ) {
                if ( Mat_VarHasUnsupported73(v[i]) )
                    return 1;
            }
            return 0;
        default:
            return 0;
    }
}

/** @if mat_devman
 * @brief Writes a matlab variable to a version 7.3 matlab file
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar pointer to the mat variable
 * @param compress option to compress the variable
 *        (only works for numeric types)
 * @retval 0 on success
 * @endif
 */
int
Mat_VarWrite73(mat_t *mat, matvar_t *matvar, int compress)
{
    hid_t id;

    if ( NULL == mat || NULL == matvar )
        return MATIO_E_BAD_ARGUMENT;
    if ( NULL == matvar->name )
        return MATIO_E_OUTPUT_BAD_DATA;
    if ( Mat_VarHasUnsupported73(matvar) )
        return MATIO_E_OPERATION_NOT_SUPPORTED;

    matvar->compression = (enum matio_compression)compress;

    id = *(hid_t *)mat->fp;
    return Mat_VarWriteNext73(id, matvar, matvar->name, &(mat->refs_id));
}

/** @if mat_devman
 * @brief Writes/appends a matlab variable to a version 7.3 matlab file
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar pointer to the mat variable
 * @param compress option to compress the variable
 *        (only works for numeric types)
 * @param dim dimension to append data
 *        (only works for numeric types)
 * @retval 0 on success
 * @endif
 */
int
Mat_VarWriteAppend73(mat_t *mat, matvar_t *matvar, int compress, int dim)
{
    hid_t id;

    if ( NULL == mat || NULL == matvar )
        return MATIO_E_BAD_ARGUMENT;
    if ( NULL == matvar->name )
        return MATIO_E_OUTPUT_BAD_DATA;
    if ( Mat_VarHasUnsupported73(matvar) )
        return MATIO_E_OPERATION_NOT_SUPPORTED;

    matvar->compression = (enum matio_compression)compress;

    id = *(hid_t *)mat->fp;
    return Mat_VarWriteAppendNext73(id, matvar, matvar->name, &(mat->refs_id), dim);
}

struct CalcDirIterData
{
    char **dir;
    size_t n;
    size_t max;
    int err;
};

static herr_t
Mat_CalcDirIterate(hid_t id, const char *name, const H5L_info_t *info, void *op_data)
{
    struct CalcDirIterData *iter_data = (struct CalcDirIterData *)op_data;

    (void)id;

    /* Only hard links are read as variables, see Mat_VarReadNextInfoIterate */
    if ( Mat_IsInternalGroup73(name) || info->type != H5L_TYPE_HARD ||
         iter_data->n >= iter_data->max )
        return 0;

    iter_data->dir[iter_data->n] = strdup(name);
    if ( NULL == iter_data->dir[iter_data->n] ) {
        iter_data->err = MATIO_E_OUT_OF_MEMORY;
        Mat_Critical("Couldn't allocate memory");
        return -1;
    }
    iter_data->n++;
    return 0;
}

/** @brief Determines a list of the variables of version 7.3 matlab file
 *
 * Determines a list of the variables of a MAT file
 * @ingroup MAT
 * @param mat Pointer to the MAT file
 * @param[out] n Number of variables in the given MAT file
 * @retval 0 on success
 */
int
Mat_CalcDir73(mat_t *mat, size_t *n)
{
    struct CalcDirIterData iter_data;
    hsize_t idx = 0;

    if ( NULL == mat || NULL == n )
        return MATIO_E_BAD_ARGUMENT;

    *n = 0;
    mat->dir = (char **)calloc(mat->num_datasets, sizeof(char *));
    if ( NULL == mat->dir ) {
        Mat_Critical("Couldn't allocate memory for the directory");
        return MATIO_E_OUT_OF_MEMORY;
    }

    /* One pass over the root group: looking a name up by index searches the
     * symbol table from the start, which is quadratic in the variable count */
    iter_data.dir = mat->dir;
    iter_data.n = 0;
    iter_data.max = mat->num_datasets;
    iter_data.err = MATIO_E_NO_ERROR;
    if ( H5Literate(*(hid_t *)mat->fp, H5_INDEX_NAME, H5_ITER_INC, &idx, Mat_CalcDirIterate,
                    &iter_data) < 0 ) {
        *n = iter_data.n;
        return iter_data.err != MATIO_E_NO_ERROR ? iter_data.err : MATIO_E_FAIL_TO_IDENTIFY;
    }
    *n = iter_data.n;
    return MATIO_E_NO_ERROR;
}

#endif
#endif
