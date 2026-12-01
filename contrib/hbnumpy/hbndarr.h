/*
 * hbnumpy internal header - ND array structure and helpers shared
 * between core.c and other modules of the library
 *
 * Copyright 2026 Srdjan Dragojlovic
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2, or (at your option)
 * any later version (with the Harbour Project special exception, see
 * core.c for full text).
 */

#ifndef HB_NDARR_H_
#define HB_NDARR_H_

#include "hbapi.h"
#include "hbapiitm.h"
#include "hbapierr.h"

HB_EXTERN_BEGIN

#define HB_ND_MAXDIM  32

typedef struct
{
   int      iDim;
   HB_SIZE  nSize;
   HB_SIZE  shape[ HB_ND_MAXDIM ];
   double * pData;
}
HB_NDARRAY, * PHB_NDARRAY;

/* new array of given shape, item with GC pointer returned in *ppItem */
extern PHB_NDARRAY hb_nd_new( int iDim, const HB_SIZE * shape, HB_BOOL fZero, PHB_ITEM * ppItem );
extern PHB_NDARRAY hb_nd_new1( HB_SIZE nLen, HB_BOOL fZero, PHB_ITEM * ppItem );
extern PHB_NDARRAY hb_nd_new2( HB_SIZE nRows, HB_SIZE nCols, HB_BOOL fZero, PHB_ITEM * ppItem );
/* ND array parameter or NULL */
extern PHB_NDARRAY hb_nd_param( int iParam );
/* ND array held by item or NULL */
extern PHB_NDARRAY hb_nd_itemArr( PHB_ITEM pItem );

extern void   hb_nd_errArg( void );
extern void   hb_nd_errShape( void );
extern double hb_nd_nan( void );

#define HB_ND_NAN  hb_nd_nan()

HB_EXTERN_END

#endif /* HB_NDARR_H_ */
