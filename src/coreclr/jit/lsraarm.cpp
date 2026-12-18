// Licensed to the .NET Foundation under one or more agreements.
// The .NET Foundation licenses this file to you under the MIT license.

#include "jitpch.h"

#ifdef TARGET_ARM

#include "lsra.h"
#include "jitgcinfo.h"

void LinearScan::BuildNode(GenTree* node)
{
    assert(!node->isContained());

    switch (node->GetOper())
    {
    case GT_LCL_LOAD:
        assert(!node->AsLclRef()->GetLcl()->IsRegCandidate());
        BuildDef(node);
        break;

    case GT_LCL_LOAD_FLD:
        if (node->AsLclLoadFld()->IsOffsetMisaligned())
        {
            BuildInternalIntDef(node);

            if (node->TypeIs(TYP_DOUBLE))
            {
                BuildInternalIntDef(node);
            }

            BuildInternalUses();
        }

        BuildDef(node);
        break;

    case GT_LCL_STORE:
        BuildLclStore(node->AsLclStore());
        break;

    case GT_LCL_STORE_FLD:
        BuildLclStoreFld(node->AsLclStoreFld());
        break;

    case GT_KEEPALIVE:
        BuildKeepAlive(node->AsUnOp());
        break;

    case GT_CKFINITE:
        BuildInternalIntDef(node);
        BuildUse(node->AsUnOp()->GetOp(0));
        BuildInternalUses();
        BuildDef(node);
        break;

    case GT_INTRINSIC:
        BuildIntrinsic(node->AsIntrinsic());
        break;

    case GT_OVF_TRUNC:
    case GT_OVF_STRUNC:
    case GT_OVF_UTRUNC:
        BuildOvfTruncate(node->AsUnOp());
        break;

    case GT_OVF_U:
        BuildOvfUnsigned(node->AsUnOp());
        break;

    case GT_CONV:
        BuildConv(node->AsUnOp());
        break;

    case GT_OVF_SCONV:
    case GT_OVF_UCONV:
        BuildOvfConv(node->AsUnOp());
        break;

    case GT_FTOS:
    case GT_FTOU:
        BuildInternalFloatDef(node, RBM_ALLFLOAT);
        setInternalRegsDelayFree = true;
        BuildUse(node->AsUnOp()->GetOp(0));
        BuildInternalUses();
        BuildDef(node);
        break;

    case GT_FNEG:
    case GT_FXT:
    case GT_FTRUNC:
    case GT_STOF:
    case GT_UTOF:
    case GT_NEG:
    case GT_NOT:
        BuildUse(node->AsUnOp()->GetOp(0));
        BuildDef(node);
        break;

    case GT_SWITCH_TABLE:
        BuildUse(node->AsOp()->GetOp(0));
        BuildUse(node->AsOp()->GetOp(1));
        break;

    case GT_SMULL:
    case GT_UMULL:
        BuildUse(node->AsOp()->GetOp(0));
        BuildUse(node->AsOp()->GetOp(1));
        BuildDef(node, TYP_INT, RBM_NONE, 0);
        BuildDef(node, TYP_INT, RBM_NONE, 1);
        break;

    case GT_FADD:
    case GT_FSUB:
    case GT_FDIV:
    case GT_MUL:
        BuildUse(node->AsOp()->GetOp(0));
        BuildUse(node->AsOp()->GetOp(1));
        BuildDef(node);
        break;

    case GT_FMUL:
    case GT_ADD_LO:
    case GT_ADD_HI:
    case GT_SUB_LO:
    case GT_SUB_HI:
    case GT_OVF_SADDC:
    case GT_OVF_UADDC:
    case GT_OVF_SSUBB:
    case GT_OVF_USUBB:
    case GT_ADD:
    case GT_SUB:
    case GT_OVF_SADD:
    case GT_OVF_UADD:
    case GT_OVF_SSUB:
    case GT_OVF_USUB:
    case GT_AND:
    case GT_OR:
    case GT_XOR:
    case GT_LSH:
    case GT_RSH:
    case GT_RSZ:
    case GT_ROR:
        BuildUse(node->AsOp()->GetOp(0));

        if (!node->AsOp()->GetOp(1)->isContained())
        {
            BuildUse(node->AsOp()->GetOp(1));
        }

        BuildDef(node);
        break;

    case GT_JMPTABLE:
    case GT_LCL_ADDR:
    case GT_CONST_ADDR:
    case GT_REG_USE:
    case GT_LABEL:
    case GT_SETCC:
        BuildDef(node);
        break;

    case GT_NOP:
    case GT_NO_OP:
    case GT_IL_OFFSET:
    case GT_START_NONGC:
    case GT_PINVOKE_PROLOG:
    case GT_PROF_HOOK:
    case GT_MEMORYBARRIER:
    case GT_JTRUE:
    case GT_JCC:
    case GT_JMP:
        break;

    case GT_INDEX_ADDR:
        BuildInternalIntDef(node);
        BuildUse(node->AsOp()->GetOp(0));
        BuildUse(node->AsOp()->GetOp(1));
        BuildInternalUses();
        BuildDef(node);
        break;

    case GT_LSH_HI:
    case GT_RSH_LO:
        BuildShiftLong(node->AsOp());
        break;

    case GT_RETURNTRAP:
        BuildUse(node->AsUnOp()->GetOp(0));
        BuildKills(node, Compiler::compHelperCallKillSet(CORINFO_HELP_STOP_FOR_GC));
        break;

    case GT_OVF_SMUL:
    case GT_OVF_UMUL:
        BuildInternalIntDef(node);
        setInternalRegsDelayFree = true;
        BuildUse(node->AsOp()->GetOp(0));
        BuildUse(node->AsOp()->GetOp(1));
        BuildInternalUses();
        BuildDef(node);
        break;

    case GT_START_PREEMPTGC:
        BuildKills(node, RBM_NONE);
        break;

    case GT_CNS_DBL:
        BuildInternalIntDef(node);

        if (node->TypeIs(TYP_DOUBLE))
        {
            BuildInternalIntDef(node);
        }

        BuildInternalUses();
        FALLTHROUGH;
    case GT_CNS_INT:
        BuildDef(node)->getInterval()->isConstant = true;
        break;

    case GT_RETURN:
        BuildReturn(node->AsUnOp());
        BuildKills(node, GetKillSetForReturn());
        break;

    case GT_RETFILT:
        if (!node->TypeIs(TYP_VOID))
        {
            assert(node->TypeIs(TYP_INT));
            BuildUse(node->AsUnOp()->GetOp(0), RBM_INTRET);
        }
        break;

    case GT_BOUNDS_CHECK:
        BuildBoundsChk(node->AsBoundsChk());
        break;

    case GT_LEA:
        BuildAddrMode(node->AsAddrMode());
        break;

    case GT_EQ:
    case GT_NE:
    case GT_LT:
    case GT_LE:
    case GT_GE:
    case GT_GT:
    case GT_CMP:
        BuildCmp(node->AsOp());
        break;

    case GT_CALL:
        BuildCall(node->AsCall());
        break;

    case GT_IND_STORE_BLK:
    case GT_IND_STORE_OBJ:
        BuildStructStore(node->AsBlk(), node->AsBlk()->GetKind(), node->AsBlk()->GetLayout());
        break;

    case GT_COPY_BLK:
    case GT_INIT_BLK:
        BuildStoreDynBlk(node->AsDynBlk());
        break;

    case GT_LCLHEAP:
        BuildLclHeap(node->AsUnOp());
        break;

    case GT_IND_STORE:
        if (GCInfo::GetWriteBarrierForm(node->AsIndStore()) != GCInfo::WBF_NoBarrier)
        {
            BuildGCWriteBarrier(node->AsIndStore());
        }
        else
        {
            BuildIndir(node->AsIndStore());
            BuildUse(node->AsIndStore()->GetValue());
        }
        break;

    case GT_IND_LOAD:
        BuildIndir(node->AsIndLoad());
        break;

    case GT_CATCH_ARG:
        BuildDef(node, RBM_EXCEPTION_OBJECT);
        break;

    case GT_ARG_STORE:
        BuildArgStore(node->AsArgStore());
        break;

    case GT_PUTARG_REG:
        BuildPutArgReg(node->AsUnOp());
        break;

    case GT_BITCAST:
        BuildBitCast(node->AsUnOp());
        break;

    case GT_INSTR:
        BuildInstr(node->AsInstr());
        break;

    default:
        unreached();
    }
}

void LinearScan::BuildBitCast(GenTreeUnOp* bitcast)
{
    GenTree* value = bitcast->GetOp(0);

    if (!value->isContained())
    {
        BuildUse(value);
    }
    else if (value->OperIs(GT_LONG))
    {
        BuildUse(value->AsOp()->GetOp(0));
        BuildUse(value->AsOp()->GetOp(1));
    }

    if (bitcast->TypeIs(TYP_LONG))
    {
        BuildDef(bitcast, TYP_INT, genRegMask(bitcast->GetRegNum(0)), 0);
        BuildDef(bitcast, TYP_INT, genRegMask(bitcast->GetRegNum(1)), 1);
    }
    else
    {
        BuildDef(bitcast, genRegMask(bitcast->GetRegNum(0)));
    }
}

void LinearScan::BuildShiftLong(GenTreeOp* node)
{
    assert(node->OperIs(GT_LSH_HI, GT_RSH_LO));

    GenTreeOp* source = node->GetOp(0)->AsOp();
    assert(source->OperIs(GT_LONG) && source->isContained());
    GenTree* sourceLo = source->GetOp(0);
    GenTree* sourceHi = source->GetOp(1);

    GenTree* shiftBy = node->GetOp(1);
    assert(shiftBy->IsContainedIntCon());

    RefPosition* sourceLoUse = BuildUse(sourceLo);
    RefPosition* sourceHiUse = BuildUse(sourceHi);
    SetDelayFree(node->OperIs(GT_LSH_HI) ? sourceLoUse : sourceHiUse);
    BuildDef(node);
}

void LinearScan::BuildAddrMode(GenTreeAddrMode* lea)
{
    if (GenTree* base = lea->GetBase())
    {
        BuildUse(base);
    }

    if (GenTree* index = lea->GetIndex())
    {
        BuildUse(index);
    }

    if (lea->GetBase() != nullptr)
    {
        if (((lea->GetIndex() != nullptr) && (lea->GetOffset() != 0)) ||
            !ArmImm::IsAddImm(lea->GetOffset(), INS_FLAGS_DONT_CARE))
        {
            BuildInternalIntDef(lea);
            BuildInternalUses();
        }
    }

    BuildDef(lea);
}

void LinearScan::BuildIndir(GenTreeIndir* indir)
{
    assert(!indir->TypeIs(TYP_STRUCT));

    GenTree* addr = indir->GetAddr();

    if (indir->IsUnaligned() && varTypeIsFloating(indir->GetType()))
    {
        BuildInternalIntDef(indir);

        if (indir->TypeIs(TYP_DOUBLE))
        {
            BuildInternalIntDef(indir);
        }
    }

    if (addr->isContained())
    {
        if (GenTreeAddrMode* lea = addr->IsAddrMode())
        {
            if (((lea->GetIndex() != nullptr) && (lea->GetOffset() != 0)) ||
                !ArmImm::IsLdStImm(lea->GetOffset(), emitTypeSize(indir->GetType())))
            {
                BuildInternalIntDef(indir);
            }
        }
    }

    BuildAddrUses(indir->GetAddr());
    BuildInternalUses();

    if (!indir->OperIs(GT_IND_STORE, GT_NULLCHECK))
    {
        BuildDef(indir);
    }
}

void LinearScan::BuildArgStore(GenTreeArgStore* store)
{
    GenTree* src = store->GetOp(0);

    if (src->TypeIs(TYP_STRUCT))
    {
        assert(src->isContained());

        BuildInternalIntDef(store);

        if (src->OperIs(GT_IND_LOAD_OBJ))
        {
            BuildAddrUses(src->AsIndLoadObj()->GetAddr());
        }

        BuildInternalUses();

        return;
    }

    BuildUse(src);
}

void LinearScan::BuildLclHeap(GenTreeUnOp* lclheap)
{
    // Size                   Init Memory    # temp regs
    // 0                      don't care     0
    // const <= 4 str instr   don't care     0
    // const < PageSize       No             0
    // > 4 reg words          Yes            1
    // variable               Yes            1
    // variable               No             1
    //
    // If the outgoing argument space is too large to encode in an "add/sub sp, icon"
    // instruction, we also need a temp (we can use the same temp register needed
    // for the other cases above, if there are multiple conditions that require a
    // temp register).

    GenTree* size         = lclheap->GetOp(0);
    unsigned tempRegCount = 0;

    if (!size->IsIntCon())
    {
        tempRegCount = 1;

        BuildUse(size);
    }
    else
    {
        assert(size->isContained());

        if (size_t sizeVal = size->AsIntCon()->GetUnsignedValue())
        {
            sizeVal = AlignUp(sizeVal, STACK_ALIGN);

            if (sizeVal / REGSIZE_BYTES > 4)
            {
                if (!compiler->info.compInitMem)
                {
                    if (sizeVal >= compiler->eeGetPageSize())
                    {
                        tempRegCount = 1;
                    }
                }
                else
                {
                    tempRegCount = 1;
                }
            }
        }
    }

    // If we have an outgoing argument space, we are going to probe that SP change, and we require
    // a temporary register for doing the probe. Note also that if the outgoing argument space is
    // large enough that it can't be directly encoded in SUB/ADD instructions, we also need a temp
    // register to load the large sized constant into a register.
    if (compiler->codeGen->outgoingArgSpaceSize > 0)
    {
        // TODO-MIKE-Review: Given the comment above shouldn't this be += 1?
        tempRegCount = 1;
    }

    // If we are needed in temporary registers we should be sure that
    // it's different from target (regCnt)
    if (tempRegCount > 0)
    {
        setInternalRegsDelayFree = true;

        for (unsigned i = 0; i < tempRegCount; i++)
        {
            BuildInternalIntDef(lclheap);
        }
    }

    BuildInternalUses();
    BuildDef(lclheap);
}

void LinearScan::BuildIntrinsic(GenTreeIntrinsic* intrinsic)
{
    switch (intrinsic->GetIntrinsic())
    {
        GenTree* op1;

    case NI_System_Math_Abs:
    case NI_System_Math_Sqrt:
        op1 = intrinsic->GetOp(0);
        assert(varTypeIsFloating(op1->GetType()) && (op1->GetType() == intrinsic->GetType()));
        BuildUse(op1);
        BuildDef(intrinsic);
        break;
    default:
        unreached();
    }
}

#endif // TARGET_ARM
