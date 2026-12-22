/*
 * Copyright (c) 2015-2026, The matio contributors
 * Copyright (c) 2008-2014, Christopher C. Hulbert
 * All rights reserved.
 *
 * SPDX-License-Identifier: BSD-2-Clause
 */

#ifndef MATIO_PRIVATE_H
#define MATIO_PRIVATE_H

#if defined(__MINGW32__) && !defined(__USE_MINGW_ANSI_STDIO)
#define __USE_MINGW_ANSI_STDIO 1
#endif

#include "matioConfig.h"
#include "matio.h"

#include <stdio.h>
#if defined(HAVE_UNISTD_H)
#include <unistd.h>
#endif

#if defined(__BORLANDC__) || defined(__MINGW32__) || defined(_MSC_VER)
#if defined(_MSC_VER) && defined(HAVE__FSEEKI64) && defined(HAVE__FTELLI64)
#define MATIO_LFS
#define mat_off_t __int64
#define fseeko _fseeki64
#define ftello _ftelli64
#elif defined(__BORLANDC__) && defined(HAVE__FSEEKI64) && defined(HAVE__FTELLI64)
#define MATIO_LFS
#define mat_off_t __int64
#define fseeko _fseeki64
#define ftello _ftelli64
#elif defined(HAVE_FSEEKO64) && defined(HAVE_FTELLO64)
#define MATIO_LFS
#define mat_off_t __int64
#define fseeko fseeko64
#define ftello ftello64
#endif
#elif defined(_FILE_OFFSET_BITS) && _FILE_OFFSET_BITS == 64 && defined(HAVE_FSEEKO) && \
    defined(HAVE_FTELLO)
#define MATIO_LFS
#define mat_off_t off_t
#endif

#if !defined(MATIO_LFS)
#define mat_off_t long
#define ftello ftell
#define fseeko fseek
#endif

#if HAVE_ZLIB
#include <zlib.h>
#endif
#if defined(MAT73) && MAT73
#include <hdf5.h>
#endif

/* Maximum number of dimensions accepted when reading MAT variables.
 * Matches HDF5's H5S_MAX_RANK when HDF5 is available. */
#if defined(MAT73) && MAT73
#define MATIO_MAX_RANK H5S_MAX_RANK
#else
#define MATIO_MAX_RANK 32
#endif

#ifndef EXTERN
#ifdef __cplusplus
#define EXTERN extern "C"
#else
#define EXTERN extern
#endif
#endif

#if HAVE_ZLIB
#define ZLIB_BYTE_PTR(a) ((Bytef *)(a))
#endif

#if !defined(READ_BLOCK_SIZE)
#define READ_BLOCK_SIZE (8192)
#endif

#define CAT_(X, Y) X##Y
#define CAT(X, Y) CAT_(X, Y)

#if defined(__GLIBC__)
#if ( __BYTE_ORDER == __BIG_ENDIAN )
#define MATIO_BE
#elif (__BYTE_ORDER == __LITTLE_ENDIAN)
#define MATIO_LE
#endif
#elif defined(_BIG_ENDIAN) && !defined(_LITTLE_ENDIAN)
#define MATIO_BE
#elif defined(_LITTLE_ENDIAN) && !defined(_BIG_ENDIAN)
#define MATIO_LE
#elif defined(__sparc) || defined(__sparc__) || defined(_POWER) || defined(__powerpc__) || \
    defined(__ppc__) || defined(__hpux) || defined(_MIPSEB) || defined(_POWER) ||          \
    defined(__s390__)
#define MATIO_BE
#elif defined(__i386__) || defined(__alpha__) || defined(__ia64) || defined(__ia64__) ||      \
    defined(_M_IX86) || defined(_M_IA64) || defined(_M_ALPHA) || defined(__amd64) ||          \
    defined(__amd64__) || defined(_M_AMD64) || defined(__x86_64) || defined(__x86_64__) ||    \
    defined(_M_X64) || defined(__bfin__) || defined(__loongarch64) || defined(__aarch64__) || \
    defined(_M_ARM64) || defined(_M_ARM)
#define MATIO_LE
#endif

/** @if mat_devman
 * @brief Matlab MAT File information
 *
 * Contains information about a Matlab MAT file
 * @ingroup mat_internal
 * @endif
 */
/** @brief In-memory byte source used to parse embedded MAT elements
 *
 * Used for data that is already decoded into memory (e.g. the MCOS
 * subsystem payload) so the element readers can run without a temporary file.
 */
typedef struct _mat_memfile_t
{
    const mat_uint8_t *data; /**< Source bytes (not owned) */
    size_t size;             /**< Number of bytes in data */
    size_t pos;              /**< Current read position */
    int eof;                 /**< Set when a read hit the end, cleared by seek */
} mat_memfile_t;

struct _mat_t
{
    void *fp;               /**< File pointer for the MAT file */
    mat_memfile_t *memfile; /**< In-memory source; if non-NULL, fp is ignored for reads */
    char *header;           /**< MAT file header string */
    char *subsys_offset;    /**< Offset */
    char *filename;         /**< Filename of the MAT file */
    int version;            /**< MAT file version */
    int byteswap;           /**< 1 if byte swapping is required, 0 otherwise */
    int mode;               /**< Access mode */
    mat_off_t bof;          /**< Beginning of file not including any header */
    size_t next_index;      /**< Index/File position of next variable to read */
    size_t num_datasets;    /**< Number of datasets in the file */
#if defined(MAT73) && MAT73
    hid_t refs_id;        /**< Id of the /#refs# group in HDF5 */
    hsize_t refs_count;   /**< Reference count during a write call */
    int refs_count_valid; /**< Whether refs_count has been initialized */
    int ref_depth;        /**< Current recursion depth when reading references */
#endif
    char **dir; /**< Names of the datasets in the file */
#if defined(MCOS) && MCOS
    void *mcos; /**< Parsed MCOS subsystem data (lazy, may be NULL) */
#endif
};

/** @if mat_devman
 * @brief internal structure for MAT variables
 * @ingroup mat_internal
 * @endif
 */
struct matvar_internal
{
#if defined(MAT73) && MAT73
    hobj_ref_t hdf5_ref; /**< Reference */
    hid_t id;            /**< Id */
#endif
    mat_off_t datapos;   /**< Offset from the beginning of the MAT file to the data */
    unsigned num_fields; /**< Number of fields */
    char **fieldnames;   /**< Pointer to fieldnames */
#if defined(MCOS) && MCOS
    char *type_name;          /**< Type system name for opaque types (e.g. "MCOS") */
    char *class_name;         /**< Class name for opaque types (e.g. "table") */
    mat_uint32_t *object_ids; /**< Object IDs for MCOS opaque variables */
    mat_uint32_t class_id;    /**< Class ID for MCOS opaque variables */
    size_t num_objects;       /**< Number of object IDs */
#endif
#if HAVE_ZLIB
    z_streamp z; /**< zlib compression state */
    void *data;  /**< Inflated data array */
#endif
};

/* snprintf.c */
#if !HAVE_VSNPRINTF
int rpl_vsnprintf(char *, size_t, const char *, va_list);
#define mat_vsnprintf rpl_vsnprintf
#else
#define mat_vsnprintf vsnprintf
#endif /* !HAVE_VSNPRINTF */
#if !HAVE_SNPRINTF
int rpl_snprintf(char *, size_t, const char *, ...);
#define mat_snprintf rpl_snprintf
#else
#define mat_snprintf snprintf
#endif /* !HAVE_SNPRINTF */
#if !HAVE_VASPRINTF
int rpl_vasprintf(char **, const char *, va_list);
#define mat_vasprintf rpl_vasprintf
#else
#define mat_vasprintf vasprintf
#endif /* !HAVE_VASPRINTF */
#if !HAVE_ASPRINTF
int rpl_asprintf(char **, const char *, ...);
#define mat_asprintf rpl_asprintf
#else
#define mat_asprintf asprintf
#endif /* !HAVE_ASPRINTF */

/* endian.c */
EXTERN double Mat_doubleSwap(double *a);
EXTERN float Mat_floatSwap(float *a);
#ifdef HAVE_MAT_INT64_T
EXTERN mat_int64_t Mat_int64Swap(mat_int64_t *a);
#endif /* HAVE_MAT_INT64_T */
#ifdef HAVE_MAT_UINT64_T
EXTERN mat_uint64_t Mat_uint64Swap(mat_uint64_t *a);
#endif /* HAVE_MAT_UINT64_T */
EXTERN mat_int32_t Mat_int32Swap(mat_int32_t *a);
EXTERN mat_uint32_t Mat_uint32Swap(mat_uint32_t *a);
EXTERN mat_int16_t Mat_int16Swap(mat_int16_t *a);
EXTERN mat_uint16_t Mat_uint16Swap(mat_uint16_t *a);

/* read_data.c */
EXTERN int ReadDoubleData(mat_t *mat, double *data, enum matio_types data_type, size_t len);
EXTERN int ReadSingleData(mat_t *mat, float *data, enum matio_types data_type, size_t len);
#ifdef HAVE_MAT_INT64_T
EXTERN int ReadInt64Data(mat_t *mat, mat_int64_t *data, enum matio_types data_type, size_t len);
#endif /* HAVE_MAT_INT64_T */
#ifdef HAVE_MAT_UINT64_T
EXTERN int ReadUInt64Data(mat_t *mat, mat_uint64_t *data, enum matio_types data_type, size_t len);
#endif /* HAVE_MAT_UINT64_T */
EXTERN int ReadInt32Data(mat_t *mat, mat_int32_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadUInt32Data(mat_t *mat, mat_uint32_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadInt16Data(mat_t *mat, mat_int16_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadUInt16Data(mat_t *mat, mat_uint16_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadInt8Data(mat_t *mat, mat_int8_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadUInt8Data(mat_t *mat, mat_uint8_t *data, enum matio_types data_type, size_t len);
EXTERN int ReadCharData(mat_t *mat, void *_data, enum matio_types data_type, size_t len);
EXTERN int ReadDataSlab1(mat_t *mat, void *data, enum matio_classes class_type,
                         enum matio_types data_type, int start, int stride, int edge);
EXTERN int ReadDataSlab2(mat_t *mat, void *data, enum matio_classes class_type,
                         enum matio_types data_type, const size_t *dims, const int *start,
                         const int *stride, const int *edge);
EXTERN int ReadDataSlabN(mat_t *mat, void *data, enum matio_classes class_type,
                         enum matio_types data_type, int rank, const size_t *dims, const int *start,
                         const int *stride, const int *edge);
#if HAVE_ZLIB
EXTERN int ReadCompressedDoubleData(mat_t *mat, z_streamp z, double *data,
                                    enum matio_types data_type, int len);
EXTERN int ReadCompressedSingleData(mat_t *mat, z_streamp z, float *data,
                                    enum matio_types data_type, int len);
#ifdef HAVE_MAT_INT64_T
EXTERN int ReadCompressedInt64Data(mat_t *mat, z_streamp z, mat_int64_t *data,
                                   enum matio_types data_type, int len);
#endif /* HAVE_MAT_INT64_T */
#ifdef HAVE_MAT_UINT64_T
EXTERN int ReadCompressedUInt64Data(mat_t *mat, z_streamp z, mat_uint64_t *data,
                                    enum matio_types data_type, int len);
#endif /* HAVE_MAT_UINT64_T */
EXTERN int ReadCompressedInt32Data(mat_t *mat, z_streamp z, mat_int32_t *data,
                                   enum matio_types data_type, int len);
EXTERN int ReadCompressedUInt32Data(mat_t *mat, z_streamp z, mat_uint32_t *data,
                                    enum matio_types data_type, int len);
EXTERN int ReadCompressedInt16Data(mat_t *mat, z_streamp z, mat_int16_t *data,
                                   enum matio_types data_type, int len);
EXTERN int ReadCompressedUInt16Data(mat_t *mat, z_streamp z, mat_uint16_t *data,
                                    enum matio_types data_type, int len);
EXTERN int ReadCompressedInt8Data(mat_t *mat, z_streamp z, mat_int8_t *data,
                                  enum matio_types data_type, int len);
EXTERN int ReadCompressedUInt8Data(mat_t *mat, z_streamp z, mat_uint8_t *data,
                                   enum matio_types data_type, int len);
EXTERN int ReadCompressedCharData(mat_t *mat, z_streamp z, void *data, enum matio_types data_type,
                                  size_t len);
EXTERN int ReadCompressedDataSlab1(mat_t *mat, z_streamp z, void *data,
                                   enum matio_classes class_type, enum matio_types data_type,
                                   int start, int stride, int edge);
EXTERN int ReadCompressedDataSlab2(mat_t *mat, z_streamp z, void *data,
                                   enum matio_classes class_type, enum matio_types data_type,
                                   const size_t *dims, const int *start, const int *stride,
                                   const int *edge);
EXTERN int ReadCompressedDataSlabN(mat_t *mat, z_streamp z, void *data,
                                   enum matio_classes class_type, enum matio_types data_type,
                                   int rank, const size_t *dims, const int *start,
                                   const int *stride, const int *edge);

/* inflate.c */
EXTERN int InflateSkip(mat_t *mat, z_streamp z, int nBytes, size_t *bytesread);
EXTERN int InflateSkipData(mat_t *mat, z_streamp z, enum matio_types data_type, int len);
EXTERN int InflateRankDims(mat_t *mat, z_streamp z, void *buf, size_t nBytes, mat_uint32_t **dims,
                           size_t *bytesread);
EXTERN int Inflate(mat_t *mat, z_streamp z, void *buf, unsigned int nBytes, size_t *bytesread);
EXTERN int InflateData(mat_t *mat, z_streamp z, void *buf, unsigned int nBytes);
#endif

/* mat.c */
EXTERN mat_complex_split_t *ComplexCalloc(size_t nbytes);
EXTERN void ComplexFree(mat_complex_split_t *complex_data);
EXTERN enum matio_types ClassType2DataType(enum matio_classes class_type);
EXTERN size_t Mat_Utf8SeqLen(mat_uint8_t c);
EXTERN int Add(size_t *res, size_t a, size_t b);
EXTERN int Mul(size_t *res, size_t a, size_t b);
EXTERN int Mat_MulDims(const matvar_t *matvar, size_t *nelems);
EXTERN size_t MatRead(const mat_t *mat, void *buf, size_t size, size_t count);
EXTERN int MatSeek(const mat_t *mat, mat_off_t offset, int whence);
EXTERN mat_off_t MatTell(const mat_t *mat);
EXTERN int MatEOF(const mat_t *mat);
EXTERN int Read(void *buf, size_t size, size_t count, mat_t *mat, size_t *bytesread);
EXTERN int IsEndOfFile(mat_t *mat, mat_off_t *fpos);
EXTERN int CheckSeekFile(mat_t *mat, mat_off_t offset);
EXTERN int CheckEdgeOverflow(int rank, const int *edge, size_t extra);

/* io.c */
#if defined(_WIN32)
EXTERN wchar_t *utf82u(const char *src);
#endif

/* mcos.c */
#if defined(MCOS) && MCOS
#define MCOS_REF_VALUE 0xDD000000U
EXTERN int ParseOpaqueMetadata(const mat_uint32_t *meta, size_t meta_nvals, matvar_t *matvar);
EXTERN int Mat_MCOS_Read5(mat_t *mat, matvar_t *matvar);
EXTERN int Mat_MCOS_Read73(mat_t *mat, matvar_t *matvar);
EXTERN int Mat_MCOS_ReadEnum(mat_t *mat, matvar_t *matvar);
EXTERN void Mat_MCOS_Free(void *mcos);
#endif
#if defined(MAT73) && MAT73
EXTERN matvar_t *Mat_VarReadFromH5Ref(mat_t *mat, hid_t container_id, hobj_ref_t ref);
EXTERN int Mat_H5CheckHardLink(hid_t loc_id, const char *name);
#endif

#endif
