/*
 * Copyright 2020, Data61, CSIRO (ABN 41 687 119 230)
 *
 * SPDX-License-Identifier: GPL-2.0-only
 */

#pragma once

#define SMMU_MAX_SID        BIT(SMMU_SID_BITS)
#define SMMU_MAX_CB         BIT(SMMU_CB_BITS)
#define SID_INVALID         SMMU_MAX_SID
#define CB_INVALID          SMMU_MAX_CB
#define ASID_INVALID        nASIDs
#define SMMU_SID_TABLE_SIZE (ROUND_UP(SMMU_MAX_SID, wordRadix) >> wordRadix)
#define SMMU_CB_TABLE_SIZE  (ROUND_UP(SMMU_MAX_CB, wordRadix) >> wordRadix)

exception_t decodeARMSIDControlInvocation(word_t label, word_t length, cptr_t cptr,
                                          cte_t *srcSlot, cap_t cap,
                                          bool_t call, word_t *buffer);

exception_t decodeARMSIDInvocation(word_t label, word_t length, cptr_t cptr,
                                   cte_t *srcSlot, cap_t cap, bool_t call, word_t *buffer);

exception_t decodeARMCBControlInvocation(word_t label, word_t length, cptr_t cptr,
                                         cte_t *srcSlot, cap_t cap,
                                         bool_t call, word_t *buffer);

exception_t decodeARMCBInvocation(word_t label, word_t length, cptr_t cptr,
                                  cte_t *srcSlot, cap_t cap, bool_t call, word_t *buffer);
exception_t smmu_delete_cb(cap_t cap);
exception_t smmu_delete_sid(cap_t cap);
void smmu_cb_delete_vspace(word_t cb, asid_t asid);
void invalidateSMMUTLBByASID(asid_t asid, word_t bind_cb);
void invalidateSMMUTLBByASIDVA(asid_t asid, vptr_t vaddr, word_t bind_cb);

