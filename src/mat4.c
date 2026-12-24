/** @file mat4.c
 * Matlab MAT version 4 file functions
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
#include "mat4.h"
#if defined(__GLIBC__)
#include <endian.h>
#endif
#include <stdlib.h>
#include <string.h>
#include <stdio.h>
#include <math.h>
#include <limits.h>
#if defined(_MSC_VER) || defined(__MINGW32__)
#define strdup _strdup
#endif

/** @if mat_devman
 * @brief Creates a new Matlab MAT version 4 file
 *
 * Tries to create a new Matlab MAT file with the given name.
 * @ingroup MAT
 * @param matname Name of MAT file to create
 * @return A pointer to the MAT file or NULL if it failed.  This is not a
 * simple FILE * and should not be used as one.
 * @endif
 */
mat_t *
Mat_Create4(const char *matname)
{
    FILE *fp;
    mat_t *mat = NULL;

#if defined(_WIN32)
    wchar_t *wname = utf82u(matname);
    if ( NULL != wname ) {
        fp = _wfopen(wname, L"w+b");
        free(wname);
    } else {
        fp = NULL;
    }
#else
    fp = fopen(matname, "w+b");
#endif
    if ( !fp )
        return NULL;

    mat = (mat_t *)malloc(sizeof(*mat));
    if ( NULL == mat ) {
        fclose(fp);
        Mat_Critical("Couldn't allocate memory for the MAT file");
        return NULL;
    }

    mat->memfile = NULL;
    mat->fp = fp;
    mat->header = NULL;
    mat->subsys_offset = NULL;
    mat->filename = strdup(matname);
    if ( NULL == mat->filename ) {
        Mat_Close(mat);
        return NULL;
    }
    mat->version = 0x0010;
    mat->byteswap = 0;
    mat->mode = MAT_ACC_RDWR;
    mat->bof = 0;
    mat->next_index = 0;
    mat->num_datasets = 0;
#if defined(MAT73) && MAT73
    mat->refs_id = -1;
#endif
    mat->dir = NULL;
#if defined(MCOS) && MCOS
    mat->mcos = NULL;
#endif

    Mat_Rewind(mat);

    return mat;
}

/** @if mat_devman
 * @brief Writes a matlab variable to a version 4 matlab file
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar pointer to the mat variable
 * @retval 0 on success
 * @endif
 */
int
Mat_VarWrite4(const mat_t *mat, const matvar_t *matvar)
{
#if defined(MATIO_LE) || defined(MATIO_BE)
    typedef struct
    {
        mat_int32_t type;
        mat_int32_t mrows;
        mat_int32_t ncols;
        mat_int32_t imagf;
        mat_int32_t namelen;
    } Fmatrix;

    Fmatrix x;

    if ( NULL == mat || NULL == matvar )
        return MATIO_E_BAD_ARGUMENT;
    if ( NULL == matvar->name || matvar->rank != 2 )
        return MATIO_E_OUTPUT_BAD_DATA;
    if ( matvar->class_type == MAT_C_SPARSE ) {
        const mat_sparse_t *sparse = (const mat_sparse_t *)matvar->data;
        if ( NULL == matvar->data || sparse->njc == 0 )
            return MATIO_E_OUTPUT_BAD_DATA;
    }

    switch ( matvar->data_type ) {
        case MAT_T_DOUBLE:
            x.type = 0;
            break;
        case MAT_T_SINGLE:
            x.type = 10;
            break;
        case MAT_T_INT32:
            x.type = 20;
            break;
        case MAT_T_INT16:
            x.type = 30;
            break;
        case MAT_T_UINT16:
            x.type = 40;
            break;
        case MAT_T_UINT8:
            x.type = 50;
            break;
        default:
            return MATIO_E_OUTPUT_BAD_DATA;
    }

#if defined(MATIO_BE)
    x.type += 1000;
#endif

    x.namelen = (mat_int32_t)strlen(matvar->name) + 1;

    /* FIXME: SEEK_END is not Guaranteed by the C standard */
    (void)MatSeek(mat, 0, SEEK_END); /* Always write at end of file */

    switch ( matvar->class_type ) {
        case MAT_C_CHAR:
            x.type++;
            /* Fall through */
        case MAT_C_DOUBLE:
        case MAT_C_SINGLE:
        case MAT_C_INT32:
        case MAT_C_INT16:
        case MAT_C_UINT16:
        case MAT_C_UINT8: {
            size_t nelems = 1;
            int err = Mat_MulDims(matvar, &nelems);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                return err;
            }

            x.mrows = (mat_int32_t)matvar->dims[0];
            x.ncols = (mat_int32_t)matvar->dims[1];
            x.imagf = matvar->isComplex ? 1 : 0;
            fwrite(&x, sizeof(Fmatrix), 1, (FILE *)mat->fp);
            fwrite(matvar->name, sizeof(char), x.namelen, (FILE *)mat->fp);
            if ( matvar->isComplex ) {
                const mat_complex_split_t *complex_data = (mat_complex_split_t *)matvar->data;
                fwrite(complex_data->Re, matvar->data_size, nelems, (FILE *)mat->fp);
                fwrite(complex_data->Im, matvar->data_size, nelems, (FILE *)mat->fp);
            } else {
                fwrite(matvar->data, matvar->data_size, nelems, (FILE *)mat->fp);
            }
            break;
        }
        case MAT_C_SPARSE: {
            mat_sparse_t *sparse;
            double tmp;
            mat_uint32_t i, j;
            size_t stride = Mat_SizeOf(matvar->data_type);
#if !defined(EXTENDED_SPARSE)
            if ( MAT_T_DOUBLE != matvar->data_type )
                break;
#endif

            sparse = (mat_sparse_t *)matvar->data;
            x.type += 2;
            x.mrows = sparse->njc > 0 ? sparse->jc[sparse->njc - 1] + 1 : 1;
            x.ncols = matvar->isComplex ? 4 : 3;
            x.imagf = 0;

            fwrite(&x, sizeof(Fmatrix), 1, (FILE *)mat->fp);
            fwrite(matvar->name, sizeof(char), x.namelen, (FILE *)mat->fp);

            for ( i = 0; i < sparse->njc - 1; i++ ) {
                for ( j = sparse->jc[i];
                      j < sparse->jc[i + 1] && j < sparse->ndata && j < sparse->nir; j++ ) {
                    tmp = sparse->ir[j] + 1;
                    fwrite(&tmp, sizeof(double), 1, (FILE *)mat->fp);
                }
            }
            tmp = (double)matvar->dims[0];
            fwrite(&tmp, sizeof(double), 1, (FILE *)mat->fp);
            for ( i = 0; i < sparse->njc - 1; i++ ) {
                for ( j = sparse->jc[i];
                      j < sparse->jc[i + 1] && j < sparse->ndata && j < sparse->nir; j++ ) {
                    tmp = i + 1;
                    fwrite(&tmp, sizeof(double), 1, (FILE *)mat->fp);
                }
            }
            tmp = (double)matvar->dims[1];
            fwrite(&tmp, sizeof(double), 1, (FILE *)mat->fp);
            tmp = 0.;
            if ( matvar->isComplex ) {
                mat_complex_split_t *complex_data = (mat_complex_split_t *)sparse->data;
                const char *re = (char *)complex_data->Re;
                const char *im = (char *)complex_data->Im;
                for ( i = 0; i < sparse->njc - 1; i++ ) {
                    for ( j = sparse->jc[i];
                          j < sparse->jc[i + 1] && j < sparse->ndata && j < sparse->nir; j++ ) {
                        fwrite(re + j * stride, stride, 1, (FILE *)mat->fp);
                    }
                }
                fwrite(&tmp, stride, 1, (FILE *)mat->fp);
                for ( i = 0; i < sparse->njc - 1; i++ ) {
                    for ( j = sparse->jc[i];
                          j < sparse->jc[i + 1] && j < sparse->ndata && j < sparse->nir; j++ ) {
                        fwrite(im + j * stride, stride, 1, (FILE *)mat->fp);
                    }
                }
            } else {
                const char *data = (char *)sparse->data;
                for ( i = 0; i < sparse->njc - 1; i++ ) {
                    for ( j = sparse->jc[i];
                          j < sparse->jc[i + 1] && j < sparse->ndata && j < sparse->nir; j++ ) {
                        fwrite(data + j * stride, stride, 1, (FILE *)mat->fp);
                    }
                }
            }
            fwrite(&tmp, stride, 1, (FILE *)mat->fp);
            break;
        }
        default:
            break;
    }

    return MATIO_E_NO_ERROR;
#else
    return MATIO_E_OPERATION_NOT_SUPPORTED;
#endif
}

/** @if mat_devman
 * @brief Reads the data of a version 4 MAT file variable
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @param matvar MAT variable pointer to read the data
 * @retval 0 on success
 * @endif
 */
int
Mat_VarRead4(mat_t *mat, matvar_t *matvar)
{
    int err;
    size_t nelems = 1;

    err = Mat_MulDims(matvar, &nelems);
    if ( err ) {
        Mat_Critical("Integer multiplication overflow");
        return err;
    }

    (void)MatSeek(mat, matvar->internal->datapos, SEEK_SET);

    switch ( matvar->class_type ) {
        case MAT_C_DOUBLE:
            matvar->data_size = sizeof(double);
            err = Mul(&matvar->nbytes, nelems, matvar->data_size);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                return err;
            }

            if ( matvar->isComplex ) {
                mat_complex_split_t *complex_data = ComplexCalloc(matvar->nbytes);
                if ( NULL != complex_data ) {
                    err =
                        ReadDoubleData(mat, (double *)complex_data->Re, matvar->data_type, nelems);
                    if ( !err ) {
                        err = ReadDoubleData(mat, (double *)complex_data->Im, matvar->data_type,
                                             nelems);
                    }
                    if ( !err ) {
                        matvar->data = complex_data;
                    } else {
                        ComplexFree(complex_data);
                        return MATIO_E_FILE_FORMAT_VIOLATION;
                    }
                } else if ( matvar->nbytes > 0 ) {
                    Mat_Critical("Couldn't allocate memory for the complex data");
                    return MATIO_E_OUT_OF_MEMORY;
                }
            } else {
                matvar->data = matvar->nbytes > 0 ? malloc(matvar->nbytes) : NULL;
                if ( NULL != matvar->data ) {
                    err = ReadDoubleData(mat, (double *)matvar->data, matvar->data_type, nelems);
                    if ( err ) {
                        free(matvar->data);
                        matvar->data = NULL;
                        return MATIO_E_FILE_FORMAT_VIOLATION;
                    }
                } else if ( matvar->nbytes > 0 ) {
                    Mat_Critical("Couldn't allocate memory for the data");
                    return MATIO_E_OUT_OF_MEMORY;
                }
            }
            /* Update data type to match format of matvar->data */
            matvar->data_type = MAT_T_DOUBLE;
            break;
        case MAT_C_CHAR:
            matvar->data_size = 1;
            matvar->nbytes = nelems;
            matvar->data = matvar->nbytes > 0 ? malloc(matvar->nbytes) : NULL;
            if ( NULL != matvar->data ) {
                err = ReadUInt8Data(mat, (mat_uint8_t *)matvar->data, matvar->data_type, nelems);
                if ( err ) {
                    free(matvar->data);
                    matvar->data = NULL;
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
            } else if ( matvar->nbytes > 0 ) {
                Mat_Critical("Couldn't allocate memory for the data");
                return MATIO_E_OUT_OF_MEMORY;
            }
            matvar->data_type = MAT_T_UINT8;
            break;
        case MAT_C_SPARSE:
            matvar->data_size = sizeof(mat_sparse_t);
            matvar->data = calloc(1, matvar->data_size);
            if ( NULL != matvar->data ) {
                double tmp;
                mat_uint32_t i;
                mat_sparse_t *sparse;
                mat_off_t fpos;
                enum matio_types data_type = MAT_T_DOUBLE;
                size_t nBytes;

                /* matvar->dims[1] either is 3 for real or 4 for complex sparse */
                matvar->isComplex = matvar->dims[1] == 4 ? 1 : 0;
                if ( 0 == matvar->dims[0] ) {
                    free(matvar->data);
                    matvar->data = NULL;
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                sparse = (mat_sparse_t *)matvar->data;
                sparse->nir = (mat_uint32_t)(matvar->dims[0] - 1);
                sparse->nzmax = sparse->nir;
                if ( sparse->nir > 0 ) {
                    err = Mul(&nBytes, sparse->nir, sizeof(mat_uint32_t));
                    if ( err ) {
                        Mat_Critical("Integer multiplication overflow");
                        return err;
                    }
                    sparse->ir = (mat_uint32_t *)malloc(nBytes);
                    if ( sparse->ir != NULL ) {
                        err = ReadUInt32Data(mat, sparse->ir, data_type, sparse->nir);
                        if ( err ) {
                            free(sparse->ir);
                            free(matvar->data);
                            matvar->data = NULL;
                            return MATIO_E_FILE_FORMAT_VIOLATION;
                        }
                        for ( i = 0; i < sparse->nir; i++ ) {
                            if ( 0 == sparse->ir[i] ) {
                                err = MATIO_E_FILE_FORMAT_VIOLATION;
                                break;
                            }
                            sparse->ir[i] = sparse->ir[i] - 1;
                        }
                        if ( err ) {
                            free(sparse->ir);
                            free(matvar->data);
                            matvar->data = NULL;
                            return err;
                        }
                    } else {
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Couldn't allocate memory for the sparse row array");
                        return MATIO_E_OUT_OF_MEMORY;
                    }
                }
                err = ReadDoubleData(mat, &tmp, data_type, 1);
                if ( err || !(tmp >= 0 && tmp <= UINT_MAX - 1) ) {
                    free(sparse->ir);
                    free(matvar->data);
                    matvar->data = NULL;
                    Mat_Critical("Invalid row dimension for sparse matrix");
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                matvar->dims[0] = (size_t)tmp;
                for ( i = 0; i < sparse->nir; i++ ) {
                    if ( (size_t)sparse->ir[i] >= matvar->dims[0] ) {
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Invalid row index for sparse matrix");
                        return MATIO_E_FILE_FORMAT_VIOLATION;
                    }
                }

                fpos = MatTell(mat);
                if ( fpos == -1L ) {
                    free(sparse->ir);
                    free(matvar->data);
                    matvar->data = NULL;
                    Mat_Critical("Couldn't determine file position");
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                (void)MatSeek(mat, sparse->nir * Mat_SizeOf(data_type), SEEK_CUR);
                err = ReadDoubleData(mat, &tmp, data_type, 1);
                if ( err || !(tmp >= 0 && tmp <= UINT_MAX - 1) ) {
                    free(sparse->ir);
                    free(matvar->data);
                    matvar->data = NULL;
                    Mat_Critical("Invalid column dimension for sparse matrix");
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                matvar->dims[1] = (size_t)tmp;
                (void)MatSeek(mat, fpos, SEEK_SET);
                if ( matvar->dims[1] > UINT_MAX - 1 ) {
                    free(sparse->ir);
                    free(matvar->data);
                    matvar->data = NULL;
                    Mat_Critical("Invalid column dimension for sparse matrix");
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                sparse->njc = (mat_uint32_t)matvar->dims[1] + 1;
                err = Mul(&nBytes, sparse->njc, sizeof(mat_uint32_t));
                if ( err ) {
                    Mat_Critical("Integer multiplication overflow");
                    return err;
                }
                if ( sparse->nir > 0 ) {
                    sparse->jc = (mat_uint32_t *)malloc(nBytes);
                    if ( sparse->jc != NULL ) {
                        mat_uint32_t *jc;
                        err = Mul(&nBytes, sparse->nir, sizeof(mat_uint32_t));
                        if ( err ) {
                            Mat_Critical("Integer multiplication overflow");
                            return err;
                        }
                        jc = (mat_uint32_t *)malloc(nBytes);
                        if ( jc != NULL ) {
                            mat_uint32_t j = 0;
                            sparse->jc[0] = 0;
                            err = ReadUInt32Data(mat, jc, data_type, sparse->nir);
                            if ( err ) {
                                free(jc);
                                free(sparse->jc);
                                free(sparse->ir);
                                free(matvar->data);
                                matvar->data = NULL;
                                return MATIO_E_FILE_FORMAT_VIOLATION;
                            }
                            for ( i = 0; i < sparse->nir; i++ ) {
                                if ( 0 == jc[i] || (size_t)jc[i] > matvar->dims[1] ) {
                                    free(jc);
                                    free(sparse->jc);
                                    free(sparse->ir);
                                    free(matvar->data);
                                    matvar->data = NULL;
                                    Mat_Critical("Invalid column index for sparse matrix");
                                    return MATIO_E_FILE_FORMAT_VIOLATION;
                                }
                            }
                            for ( i = 1; i < sparse->njc - 1; i++ ) {
                                while ( j < sparse->nir && jc[j] <= i )
                                    j++;
                                sparse->jc[i] = j;
                            }
                            free(jc);
                            /* terminating nnz */
                            sparse->jc[sparse->njc - 1] = sparse->nir;
                        } else {
                            free(sparse->jc);
                            free(sparse->ir);
                            free(matvar->data);
                            matvar->data = NULL;
                            Mat_Critical("Couldn't allocate memory for the sparse index array");
                            return MATIO_E_OUT_OF_MEMORY;
                        }
                    } else {
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Couldn't allocate memory for the sparse index array");
                        return MATIO_E_OUT_OF_MEMORY;
                    }
                } else {
                    sparse->jc = (mat_uint32_t *)calloc(nBytes, 1);
                    if ( NULL == sparse->jc ) {
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Couldn't allocate memory for the sparse index array");
                        return MATIO_E_OUT_OF_MEMORY;
                    }
                }
                err = ReadDoubleData(mat, &tmp, data_type, 1);
                if ( err ) {
                    free(sparse->jc);
                    free(sparse->ir);
                    free(matvar->data);
                    matvar->data = NULL;
                    return MATIO_E_FILE_FORMAT_VIOLATION;
                }
                sparse->ndata = sparse->nir;
                data_type = matvar->data_type;
#if !defined(EXTENDED_SPARSE)
                /* Without extended sparse support the values are always read as
                   double, so the destination buffer must be sized for double
                   regardless of the type declared in the file. */
                matvar->data_type = MAT_T_DOUBLE;
#endif
                if ( matvar->isComplex ) {
                    mat_complex_split_t *complex_data;
                    err = Mul(&nBytes, sparse->ndata, Mat_SizeOf(matvar->data_type));
                    if ( err ) {
                        free(sparse->jc);
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Integer multiplication overflow");
                        return err;
                    }
                    complex_data = ComplexCalloc(nBytes);
                    if ( NULL != complex_data ) {
                        sparse->data = complex_data;
#if defined(EXTENDED_SPARSE)
                        switch ( data_type ) {
                            case MAT_T_DOUBLE:
                                err = ReadDoubleData(mat, (double *)complex_data->Re, data_type,
                                                     sparse->ndata);
                                if ( !err ) {
                                    err = ReadDoubleData(mat, &tmp, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadDoubleData(mat, (double *)complex_data->Im, data_type,
                                                         sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadDoubleData(mat, &tmp, data_type, 1);
                                }
                                break;
                            case MAT_T_SINGLE: {
                                float tmp2;
                                err = ReadSingleData(mat, (float *)complex_data->Re, data_type,
                                                     sparse->ndata);
                                if ( !err ) {
                                    err = ReadSingleData(mat, &tmp2, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadSingleData(mat, (float *)complex_data->Im, data_type,
                                                         sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadSingleData(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_INT32: {
                                mat_int32_t tmp2;
                                err = ReadInt32Data(mat, (mat_int32_t *)complex_data->Re, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadInt32Data(mat, &tmp2, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadInt32Data(mat, (mat_int32_t *)complex_data->Im,
                                                        data_type, sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadInt32Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_INT16: {
                                mat_int16_t tmp2;
                                err = ReadInt16Data(mat, (mat_int16_t *)complex_data->Re, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadInt16Data(mat, &tmp2, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadInt16Data(mat, (mat_int16_t *)complex_data->Im,
                                                        data_type, sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadInt16Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_UINT16: {
                                mat_uint16_t tmp2;
                                err = ReadUInt16Data(mat, (mat_uint16_t *)complex_data->Re,
                                                     data_type, sparse->ndata);
                                if ( !err ) {
                                    err = ReadUInt16Data(mat, &tmp2, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadUInt16Data(mat, (mat_uint16_t *)complex_data->Im,
                                                         data_type, sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadUInt16Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_UINT8: {
                                mat_uint8_t tmp2;
                                err = ReadUInt8Data(mat, (mat_uint8_t *)complex_data->Re, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadUInt8Data(mat, &tmp2, data_type, 1);
                                }
                                if ( !err ) {
                                    err = ReadUInt8Data(mat, (mat_uint8_t *)complex_data->Im,
                                                        data_type, sparse->ndata);
                                }
                                if ( !err ) {
                                    err = ReadUInt8Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            default:
                                ComplexFree(complex_data);
                                free(sparse->jc);
                                free(sparse->ir);
                                free(matvar->data);
                                matvar->data = NULL;
                                Mat_Critical(
                                    "Mat_VarRead4: %d is not a supported data type for "
                                    "extended sparse",
                                    data_type);
                                return MATIO_E_FILE_FORMAT_VIOLATION;
                        }
#else
                        err = ReadDoubleData(mat, (double *)complex_data->Re, data_type,
                                             sparse->ndata);
                        if ( !err ) {
                            err = ReadDoubleData(mat, &tmp, data_type, 1);
                        }
                        if ( !err ) {
                            err = ReadDoubleData(mat, (double *)complex_data->Im, data_type,
                                                 sparse->ndata);
                        }
                        if ( !err ) {
                            err = ReadDoubleData(mat, &tmp, data_type, 1);
                        }
#endif
                        if ( err ) {
                            ComplexFree(complex_data);
                            free(sparse->jc);
                            free(sparse->ir);
                            free(matvar->data);
                            matvar->data = NULL;
                            return MATIO_E_FILE_FORMAT_VIOLATION;
                        }
                    } else {
                        free(sparse->jc);
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Couldn't allocate memory for the complex sparse data");
                        return MATIO_E_OUT_OF_MEMORY;
                    }
                } else if ( sparse->ndata > 0 ) {
                    err = Mul(&nBytes, sparse->ndata, Mat_SizeOf(matvar->data_type));
                    if ( err ) {
                        free(sparse->jc);
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Integer multiplication overflow");
                        return err;
                    }
                    sparse->data = malloc(nBytes);
                    if ( sparse->data != NULL ) {
#if defined(EXTENDED_SPARSE)
                        switch ( data_type ) {
                            case MAT_T_DOUBLE:
                                err = ReadDoubleData(mat, (double *)sparse->data, data_type,
                                                     sparse->ndata);
                                if ( !err ) {
                                    err = ReadDoubleData(mat, &tmp, data_type, 1);
                                }
                                break;
                            case MAT_T_SINGLE: {
                                float tmp2;
                                err = ReadSingleData(mat, (float *)sparse->data, data_type,
                                                     sparse->ndata);
                                if ( !err ) {
                                    err = ReadSingleData(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_INT32: {
                                mat_int32_t tmp2;
                                err = ReadInt32Data(mat, (mat_int32_t *)sparse->data, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadInt32Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_INT16: {
                                mat_int16_t tmp2;
                                err = ReadInt16Data(mat, (mat_int16_t *)sparse->data, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadInt16Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_UINT16: {
                                mat_uint16_t tmp2;
                                err = ReadUInt16Data(mat, (mat_uint16_t *)sparse->data, data_type,
                                                     sparse->ndata);
                                if ( !err ) {
                                    err = ReadUInt16Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            case MAT_T_UINT8: {
                                mat_uint8_t tmp2;
                                err = ReadUInt8Data(mat, (mat_uint8_t *)sparse->data, data_type,
                                                    sparse->ndata);
                                if ( !err ) {
                                    err = ReadUInt8Data(mat, &tmp2, data_type, 1);
                                }
                                break;
                            }
                            default:
                                free(sparse->data);
                                free(sparse->jc);
                                free(sparse->ir);
                                free(matvar->data);
                                matvar->data = NULL;
                                Mat_Critical(
                                    "Mat_VarRead4: %d is not a supported data type for "
                                    "extended sparse",
                                    data_type);
                                return MATIO_E_FILE_FORMAT_VIOLATION;
                        }
#else
                        err = ReadDoubleData(mat, (double *)sparse->data, data_type, sparse->ndata);
                        if ( !err ) {
                            err = ReadDoubleData(mat, &tmp, data_type, 1);
                        }
#endif
                        if ( err ) {
                            free(sparse->data);
                            free(sparse->jc);
                            free(sparse->ir);
                            free(matvar->data);
                            matvar->data = NULL;
                            return MATIO_E_FILE_FORMAT_VIOLATION;
                        }
                    } else {
                        free(sparse->jc);
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        Mat_Critical("Couldn't allocate memory for the sparse data");
                        return MATIO_E_OUT_OF_MEMORY;
                    }
                } else {
                    err = ReadDoubleData(mat, &tmp, data_type, 1);
                    if ( err ) {
                        free(sparse->data);
                        free(sparse->jc);
                        free(sparse->ir);
                        free(matvar->data);
                        matvar->data = NULL;
                        return MATIO_E_FILE_FORMAT_VIOLATION;
                    }
                }
                break;
            } else {
                Mat_Critical("Couldn't allocate memory for the data");
                return MATIO_E_OUT_OF_MEMORY;
            }
        default:
            Mat_Critical("MAT V4 data type error");
            return MATIO_E_FILE_FORMAT_VIOLATION;
    }

    return MATIO_E_NO_ERROR;
}

/** @if mat_devman
 * @brief Reads a slab of data from a version 4 MAT file for the @c matvar variable
 *
 * @ingroup mat_internal
 * @param mat Version 4 MAT file pointer
 * @param matvar pointer to the mat variable
 * @param data pointer to store the read data in (must be of size
 *             edge[0]*...edge[rank-1]*Mat_SizeOfClass(matvar->class_type))
 * @param start index to start reading data in each dimension
 * @param stride write data every @c stride elements in each dimension
 * @param edge number of elements to read in each dimension
 * @retval 0 on success
 * @endif
 */
int
Mat_VarReadData4(mat_t *mat, const matvar_t *matvar, void *data, const int *start,
                 const int *stride, const int *edge)
{
    int err = MATIO_E_NO_ERROR;

    (void)MatSeek(mat, matvar->internal->datapos, SEEK_SET);

    switch ( matvar->data_type ) {
        case MAT_T_DOUBLE:
        case MAT_T_SINGLE:
        case MAT_T_INT32:
        case MAT_T_INT16:
        case MAT_T_UINT16:
        case MAT_T_UINT8:
            break;
        default:
            return MATIO_E_FILE_FORMAT_VIOLATION;
    }

    if ( matvar->rank == 2 ) {
        if ( (size_t)stride[0] * (edge[0] - 1) + start[0] + 1 > matvar->dims[0] )
            return MATIO_E_BAD_ARGUMENT;
        if ( (size_t)stride[1] * (edge[1] - 1) + start[1] + 1 > matvar->dims[1] )
            return MATIO_E_BAD_ARGUMENT;
        if ( matvar->isComplex ) {
            mat_complex_split_t *cdata = (mat_complex_split_t *)data;
            size_t nbytes = Mat_SizeOf(matvar->data_type);
            err = Mat_MulDims(matvar, &nbytes);
            if ( err ) {
                Mat_Critical("Integer multiplication overflow");
                return err;
            }

            err = ReadDataSlab2(mat, cdata->Re, matvar->class_type, matvar->data_type, matvar->dims,
                                start, stride, edge);
            if ( err ) {
                return err;
            }
            (void)MatSeek(mat, matvar->internal->datapos + nbytes, SEEK_SET);
            err = ReadDataSlab2(mat, cdata->Im, matvar->class_type, matvar->data_type, matvar->dims,
                                start, stride, edge);
        } else {
            err = ReadDataSlab2(mat, data, matvar->class_type, matvar->data_type, matvar->dims,
                                start, stride, edge);
        }
    } else if ( matvar->isComplex ) {
        mat_complex_split_t *cdata = (mat_complex_split_t *)data;
        size_t nbytes = Mat_SizeOf(matvar->data_type);
        err = Mat_MulDims(matvar, &nbytes);
        if ( err ) {
            Mat_Critical("Integer multiplication overflow");
            return err;
        }

        err = ReadDataSlabN(mat, cdata->Re, matvar->class_type, matvar->data_type, matvar->rank,
                            matvar->dims, start, stride, edge);
        if ( err ) {
            return err;
        }
        (void)MatSeek(mat, matvar->internal->datapos + nbytes, SEEK_SET);
        err = ReadDataSlabN(mat, cdata->Im, matvar->class_type, matvar->data_type, matvar->rank,
                            matvar->dims, start, stride, edge);
    } else {
        err = ReadDataSlabN(mat, data, matvar->class_type, matvar->data_type, matvar->rank,
                            matvar->dims, start, stride, edge);
    }

    return err;
}

/** @brief Reads a subset of a MAT variable using a 1-D indexing
 *
 * Reads data from a MAT variable using a linear (1-D) indexing mode. The
 * variable must have been read by Mat_VarReadInfo.
 * @ingroup MAT
 * @param mat MAT file to read data from
 * @param matvar MAT variable information
 * @param data pointer to store data in (must be pre-allocated)
 * @param start starting index
 * @param stride stride of data
 * @param edge number of elements to read
 * @retval 0 on success
 */
int
Mat_VarReadDataLinear4(mat_t *mat, matvar_t *matvar, void *data, int start, int stride, int edge)
{
    int err;
    size_t nelems = 1;

    err = Mat_MulDims(matvar, &nelems);
    if ( err ) {
        Mat_Critical("Integer multiplication overflow");
        return err;
    }

    (void)MatSeek(mat, matvar->internal->datapos, SEEK_SET);

    matvar->data_size = (int)Mat_SizeOf(matvar->data_type);

    if ( (size_t)stride * (edge - 1) + start + 1 > nelems ) {
        return MATIO_E_BAD_ARGUMENT;
    }
    if ( matvar->isComplex ) {
        mat_complex_split_t *complex_data = (mat_complex_split_t *)data;
        err = Mul(&nelems, nelems, matvar->data_size);
        if ( err ) {
            Mat_Critical("Integer multiplication overflow");
            return err;
        }

        err = ReadDataSlab1(mat, complex_data->Re, matvar->class_type, matvar->data_type, start,
                            stride, edge);
        if ( err ) {
            return err;
        }
        (void)MatSeek(mat, matvar->internal->datapos + nelems, SEEK_SET);
        err = ReadDataSlab1(mat, complex_data->Im, matvar->class_type, matvar->data_type, start,
                            stride, edge);
    } else {
        err = ReadDataSlab1(mat, data, matvar->class_type, matvar->data_type, start, stride, edge);
    }

    return err;
}

/** @if mat_devman
 * @brief Reads the header information for the next MAT variable in a version 4 MAT file
 *
 * @ingroup mat_internal
 * @param mat MAT file pointer
 * @return pointer to the MAT variable or NULL
 * @endif
 */
matvar_t *
Mat_VarReadNextInfo4(mat_t *mat)
{
    int M, O, data_type, class_type;
    mat_int32_t tmp;
    mat_off_t nBytes, fpos;
    matvar_t *matvar = NULL;
    union {
        mat_uint32_t u;
        mat_uint8_t c[4];
    } endian;

    if ( mat == NULL || mat->fp == NULL )
        return NULL;

    if ( IsEndOfFile(mat, &fpos) )
        return NULL;

    if ( fpos == -1L )
        return NULL;

    {
        size_t nbytes = 0;
        int err = Read(&tmp, sizeof(mat_int32_t), 1, mat, &nbytes);
        if ( err || 0 == nbytes )
            return NULL;
    }

    endian.u = 0x01020304;

    /* See if MOPT may need byteswapping */
    if ( tmp < 0 || tmp > 4052 ) {
        if ( Mat_int32Swap(&tmp) > 4052 ) {
            return NULL;
        }
    }

    M = (int)floor(tmp / 1000.0);
    switch ( M ) {
        case 0:
            /* IEEE little endian */
            mat->byteswap = endian.c[0] != 4;
            break;
        case 1:
            /* IEEE big endian */
            mat->byteswap = endian.c[0] != 1;
            break;
        default:
            /* VAX, Cray, or bogus */
            return NULL;
    }

    tmp -= M * 1000;
    O = (int)floor(tmp / 100.0);
    /* O must be zero */
    if ( 0 != O ) {
        return NULL;
    }

    if ( NULL == (matvar = Mat_VarCalloc()) )
        return NULL;

    tmp -= O * 100;
    data_type = (int)floor(tmp / 10.0);
    /* Convert the V4 data type */
    switch ( data_type ) {
        case 0:
            matvar->data_type = MAT_T_DOUBLE;
            break;
        case 1:
            matvar->data_type = MAT_T_SINGLE;
            break;
        case 2:
            matvar->data_type = MAT_T_INT32;
            break;
        case 3:
            matvar->data_type = MAT_T_INT16;
            break;
        case 4:
            matvar->data_type = MAT_T_UINT16;
            break;
        case 5:
            matvar->data_type = MAT_T_UINT8;
            break;
        default:
            Mat_VarFree(matvar);
            return NULL;
    }

    tmp -= data_type * 10;
    class_type = (int)floor(tmp / 1.0);
    switch ( class_type ) {
        case 0:
            matvar->class_type = MAT_C_DOUBLE;
            break;
        case 1:
            matvar->class_type = MAT_C_CHAR;
            break;
        case 2:
            matvar->class_type = MAT_C_SPARSE;
            break;
        default:
            Mat_VarFree(matvar);
            return NULL;
    }

    matvar->rank = 2;
    matvar->dims = (size_t *)calloc(2, sizeof(*matvar->dims));
    if ( NULL == matvar->dims ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( 0 != Read(&tmp, sizeof(int), 1, mat, NULL) ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( mat->byteswap )
        Mat_int32Swap(&tmp);
    if ( tmp < 0 ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    matvar->dims[0] = tmp;

    if ( 0 != Read(&tmp, sizeof(int), 1, mat, NULL) ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( mat->byteswap )
        Mat_int32Swap(&tmp);
    if ( tmp < 0 ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    matvar->dims[1] = tmp;

    if ( 0 != Read(&tmp, sizeof(int), 1, mat, NULL) ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( mat->byteswap )
        Mat_int32Swap(&tmp);
    matvar->isComplex = tmp != 0;
    if ( matvar->isComplex && MAT_C_CHAR == matvar->class_type ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( 0 != Read(&tmp, sizeof(int), 1, mat, NULL) ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( mat->byteswap )
        Mat_int32Swap(&tmp);
    /* Check that the length of the variable name is at least 1 */
    if ( tmp < 1 ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    matvar->name = (char *)malloc(tmp);
    if ( NULL == matvar->name ) {
        Mat_VarFree(matvar);
        return NULL;
    }
    if ( 0 != Read(matvar->name, sizeof(char), tmp, mat, NULL) ) {
        Mat_VarFree(matvar);
        return NULL;
    } else {
        matvar->name[tmp - 1] = '\0';
    }

    matvar->internal->datapos = MatTell(mat);
    if ( matvar->internal->datapos == -1L ) {
        Mat_VarFree(matvar);
        Mat_Critical("Couldn't determine file position");
        return NULL;
    }
    {
        int err;
        size_t tmp2 = Mat_SizeOf(matvar->data_type);
        if ( matvar->isComplex )
            tmp2 *= 2;
        err = Mat_MulDims(matvar, &tmp2);
        if ( err ) {
            Mat_VarFree(matvar);
            Mat_Critical("Integer multiplication overflow");
            return NULL;
        }

        nBytes = (mat_off_t)tmp2;
    }
    (void)MatSeek(mat, nBytes, SEEK_CUR);

    return matvar;
}
