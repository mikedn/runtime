// Licensed to the .NET Foundation under one or more agreements.
// The .NET Foundation licenses this file to you under the MIT license.

#pragma once

#include "compiler.h"

class DecomposeLongs
{
    Compiler*   m_compiler;
    LIR::Range* m_range;

public:
    DecomposeLongs(Compiler* compiler) : m_compiler(compiler)
    {
    }

    void PromoteLongLocals();
    void DecomposeBlock(BasicBlock* block);

private:
    inline LIR::Range& Range() const
    {
        return *m_range;
    }

    // Driver functions
    void     DecomposeRangeHelper();
    GenTree* DecomposeNode(GenTree* tree);

    // Per-node type decompose cases
    GenTree* DecomposeLclLoad(LIR::Use& use);
    GenTree* DecomposeLclLoadFld(LIR::Use& use);
    GenTree* DecomposeLclStore(LIR::Use& use);
    GenTree* DecomposeLclStoreFld(LIR::Use& use);
    GenTree* DecomposeOvfUnsigned(LIR::Use& use);
    GenTree* DecomposeSignExtend(LIR::Use& use);
    GenTree* DecomposeUnsignedExtend(LIR::Use& use);
    GenTree* DecomposeCnsLng(LIR::Use& use);
    GenTree* DecomposeCall(LIR::Use& use);
    GenTree* DecomposeBitCast(LIR::Use& use);
    GenTree* DecomposeIndLoad(LIR::Use& use);
    GenTree* DecomposeIndStore(LIR::Use& use);
    GenTree* DecomposeNot(LIR::Use& use);
    GenTree* DecomposeBswap(LIR::Use& use);
    GenTree* DecomposeNeg(LIR::Use& use);
    GenTree* DecomposeAddSub(LIR::Use& use);
    GenTree* DecomposeBitwise(LIR::Use& use);
    GenTree* DecomposeShift(LIR::Use& use);
    GenTree* DecomposeRotate(LIR::Use& use);
    GenTree* DecomposeMul(LIR::Use& use);
    GenTree* DecomposeUMod(LIR::Use& use);
#ifdef FEATURE_HW_INTRINSICS
    GenTree* DecomposeHWIntrinsic(LIR::Use& use);
    GenTree* DecomposeVecExtract(LIR::Use& use, GenTreeHWIntrinsic* node);
#endif

    GenTree* OptimizeTruncate(GenTreeUnOp* trunc, GenTree* nextNode);
    GenTree* FinalizeDecomposition(LIR::Use& use, GenTree* loResult, GenTree* hiResult, GenTree* insertResultAfter);
    GenTreeLclLoad* RepresentOpAsLclLoad(GenTree* op, GenTree* user, GenTree** edge);
    GenTree* DecomposeIndAddr(GenTreeIndir* ind, GenTree*& addr);
    GenTree* StoreMultiRegNodeToLcl(LIR::Use& use);
};
