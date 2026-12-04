// Licensed to the .NET Foundation under one or more agreements.
// The .NET Foundation licenses this file to you under the MIT license.

#include "jitpch.h"
#include "smallhash.h"
#include "sideeffects.h"

LIR::Use::Use() : m_range(nullptr), m_edge(nullptr), m_user(nullptr)
{
}

LIR::Use::Use(Range& range, GenTree** edge, GenTree* user) : m_range(&range), m_edge(edge), m_user(user)
{
    AssertIsValid();
}

LIR::Use::Use(const Use& other)
{
    *this = other;
}

LIR::Use& LIR::Use::operator=(const Use& other)
{
    m_range = other.m_range;
    m_user  = other.m_user;
    m_edge  = other.IsDummyUse() ? &m_user : other.m_edge;

    assert(IsDummyUse() == other.IsDummyUse());
    return *this;
}

LIR::Use& LIR::Use::operator=(Use&& other)
{
    *this = other;
    return *this;
}

// This method is provided as a convenience to allow transforms to work
// uniformly over Use values. It allows the creation of a Use given a node
// that is not used.
LIR::Use LIR::Use::GetDummyUse(Range& range, GenTree* node)
{
    assert(node != nullptr);

    Use dummyUse;
    dummyUse.m_range = &range;
    dummyUse.m_user  = node;
    dummyUse.m_edge  = &dummyUse.m_user;

    assert(dummyUse.IsInitialized());
    return dummyUse;
}

// This method must be called before attempting to call the User() method
// below: for dummy uses, the user is the same node as the def.
bool LIR::Use::IsDummyUse() const
{
    return m_edge == &m_user;
}

GenTree* LIR::Use::User() const
{
    assert(IsInitialized());
    assert(!IsDummyUse());

    return m_user;
}

GenTree* LIR::Use::Def() const
{
    assert(IsInitialized());

    return *m_edge;
}

bool LIR::Use::IsInitialized() const
{
    return (m_range != nullptr) && (m_user != nullptr) && (m_edge != nullptr);
}

void LIR::Use::AssertIsValid() const
{
    assert(IsInitialized());
    assert(m_range->Contains(m_user));
    assert(Def() != nullptr);

    assert(m_user->FindUse(Def()) == m_edge);
}

void LIR::Use::SetDef(GenTree* def)
{
    assert(def != nullptr);
    assert(IsInitialized());
    assert(IsDummyUse() || m_range->Contains(m_user));
    assert(m_range->Contains(def));

    *m_edge = def;
}

// Assigns the def for this use to a local and points the use to a use
// of that local. If no local number is provided, creates a new local.
LclVarDsc* LIR::Use::ReplaceWithLclLoad(Compiler* compiler, LclVarDsc* lcl, GenTreeLclStore** newStore)
{
    assert(IsInitialized());
    assert(m_range->Contains(m_user));
    assert(m_range->Contains(*m_edge));

    if (lcl == nullptr)
    {
        lcl = compiler->lvaAllocTemp(true DEBUGARG("LIR temp"));
    }

    GenTree*  def  = *m_edge;
    var_types type = varActualType(def->GetType());

    // Currently we don't create struct temps in lowering.
    assert(type != TYP_STRUCT);

    if (lcl->GetType() != TYP_UNDEF)
    {
        assert(varActualType(lcl->GetType()) == type);
    }
    else if (varTypeIsVec(type))
    {
        lcl->lvType = varTypeTargetVec(type);
    }
    else
    {
        lcl->SetType(type);
    }

    GenTreeLclStore* store = compiler->gtNewLclStore(lcl, type, def);
    GenTreeLclLoad*  load  = compiler->gtNewLclLoad(lcl, type);
    m_range->InsertAfter(def, store, load);

    SetDef(load);

    JITDUMPLIRNODE(store, "ReplaceWithLclLoad created store :\n");

    if (newStore != nullptr)
    {
        *newStore = store;
    }

    return lcl;
}

LIR::ReadOnlyRange::ReadOnlyRange() : m_firstNode(nullptr), m_lastNode(nullptr)
{
}

LIR::ReadOnlyRange::ReadOnlyRange(ReadOnlyRange&& other) : m_firstNode(other.m_firstNode), m_lastNode(other.m_lastNode)
{
#ifdef DEBUG
    other.m_firstNode = nullptr;
    other.m_lastNode  = nullptr;
#endif
}

LIR::ReadOnlyRange::ReadOnlyRange(GenTree* firstNode, GenTree* lastNode) : m_firstNode(firstNode), m_lastNode(lastNode)
{
    assert((m_firstNode == nullptr) == (m_lastNode == nullptr));
    assert((m_firstNode == m_lastNode) || (Contains(m_lastNode)));
}

GenTree* LIR::ReadOnlyRange::FirstNode() const
{
    return m_firstNode;
}

GenTree* LIR::ReadOnlyRange::LastNode() const
{
    return m_lastNode;
}

bool LIR::ReadOnlyRange::IsEmpty() const
{
    assert((m_firstNode == nullptr) == (m_lastNode == nullptr));
    return m_firstNode == nullptr;
}

LIR::ReadOnlyRange::Iterator LIR::ReadOnlyRange::begin() const
{
    return Iterator(m_firstNode);
}

LIR::ReadOnlyRange::Iterator LIR::ReadOnlyRange::end() const
{
    return Iterator(m_lastNode == nullptr ? nullptr : m_lastNode->gtNext);
}

LIR::ReadOnlyRange::ReverseIterator LIR::ReadOnlyRange::rbegin() const
{
    return ReverseIterator(m_lastNode);
}

LIR::ReadOnlyRange::ReverseIterator LIR::ReadOnlyRange::rend() const
{
    return ReverseIterator(m_firstNode == nullptr ? nullptr : m_firstNode->gtPrev);
}

#ifdef DEBUG

bool LIR::ReadOnlyRange::Contains(GenTree* node) const
{
    assert(node != nullptr);

    // TODO-LIR: derive this from the # of nodes in the function as well as
    // the debug level. Checking small functions is pretty cheap; checking
    // large functions is not.
    if (JitConfig.JitExpensiveDebugCheckLevel() < 2)
    {
        return true;
    }

    for (GenTree* n : *this)
    {
        if (n == node)
        {
            return true;
        }
    }

    return false;
}

#endif

LIR::Range::Range() : ReadOnlyRange()
{
}

LIR::Range::Range(Range&& other) : ReadOnlyRange(std::move(other))
{
}

LIR::Range::Range(GenTree* firstNode, GenTree* lastNode) : ReadOnlyRange(firstNode, lastNode)
{
}

GenTree* LIR::Range::FirstNonCatchArgNode() const
{
    for (GenTree* node : *this)
    {
        if (node->OperIs(GT_CATCH_ARG))
        {
            continue;
        }

        if ((node->OperIs(GT_LCL_STORE)) && (node->AsLclStore()->GetValue()->OperIs(GT_CATCH_ARG)))
        {
            continue;
        }

        return node;
    }

    return nullptr;
}

// insertionPoint may be null, to insert the node at the end of the range.
void LIR::Range::InsertBefore(GenTree* insertionPoint, GenTree* node)
{
    assert(node != nullptr);
    assert(node->gtPrev == nullptr);
    assert(node->gtNext == nullptr);

    FinishInsertBefore(insertionPoint, node, node);
}

void LIR::Range::InsertAtBeginning(GenTree* node)
{
    InsertBefore(m_firstNode, node);
}

GenTree* LIR::Range::MoveBefore(GenTree* before, GenTree* node)
{
    if (node->gtNext != before)
    {
        Unlink(node);
        InsertBefore(before, node);
    }

    return node;
}

void LIR::Range::InsertBefore(GenTree* insertionPoint, GenTree* node1, GenTree* node2)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);

    node1->gtNext = node2;
    node2->gtPrev = node1;

    FinishInsertBefore(insertionPoint, node1, node2);
}

void LIR::Range::InsertBefore(GenTree* insertionPoint, GenTree* node1, GenTree* node2, GenTree* node3)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);
    assert(node3 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);
    assert(node3->gtNext == nullptr);
    assert(node3->gtPrev == nullptr);

    node1->gtNext = node2;

    node2->gtPrev = node1;
    node2->gtNext = node3;

    node3->gtPrev = node2;

    FinishInsertBefore(insertionPoint, node1, node3);
}

void LIR::Range::InsertBefore(GenTree* insertionPoint, GenTree* node1, GenTree* node2, GenTree* node3, GenTree* node4)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);
    assert(node3 != nullptr);
    assert(node4 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);
    assert(node3->gtNext == nullptr);
    assert(node3->gtPrev == nullptr);
    assert(node4->gtNext == nullptr);
    assert(node4->gtPrev == nullptr);

    node1->gtNext = node2;

    node2->gtPrev = node1;
    node2->gtNext = node3;

    node3->gtPrev = node2;
    node3->gtNext = node4;

    node4->gtPrev = node3;

    FinishInsertBefore(insertionPoint, node1, node4);
}

void LIR::Range::InsertBefore(GenTree* insertionPoint, Range&& range)
{
    assert(!range.IsEmpty());
    FinishInsertBefore(insertionPoint, range.m_firstNode, range.m_lastNode);
}

void LIR::Range::InsertAtBeginning(Range&& range)
{
    InsertBefore(m_firstNode, std::move(range));
}

void LIR::Range::FinishInsertBefore(GenTree* insertionPoint, GenTree* first, GenTree* last)
{
    assert(first != nullptr);
    assert(last != nullptr);
    assert(first->gtPrev == nullptr);
    assert(last->gtNext == nullptr);

    if (insertionPoint == nullptr)
    {
        if (m_firstNode == nullptr)
        {
            m_firstNode = first;
        }
        else
        {
            assert(m_lastNode != nullptr);
            assert(m_lastNode->gtNext == nullptr);
            m_lastNode->gtNext = first;
            first->gtPrev      = m_lastNode;
        }

        m_lastNode = last;
    }
    else
    {
        assert(Contains(insertionPoint));

        first->gtPrev = insertionPoint->gtPrev;

        if (first->gtPrev == nullptr)
        {
            assert(insertionPoint == m_firstNode);
            m_firstNode = first;
        }
        else
        {
            first->gtPrev->gtNext = first;
        }

        last->gtNext           = insertionPoint;
        insertionPoint->gtPrev = last;
    }
}

// insertionPoint may be null, to insert the node at the beginning of the range.
void LIR::Range::InsertAfter(GenTree* insertionPoint, GenTree* node)
{
    assert(node != nullptr);

    assert(node->gtNext == nullptr);
    assert(node->gtPrev == nullptr);

    FinishInsertAfter(insertionPoint, node, node);
}

void LIR::Range::InsertAtEnd(GenTree* node)
{
    InsertAfter(m_lastNode, node);
}

void LIR::Range::InsertAfter(GenTree* insertionPoint, GenTree* node1, GenTree* node2)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);

    node1->gtNext = node2;
    node2->gtPrev = node1;

    FinishInsertAfter(insertionPoint, node1, node2);
}

void LIR::Range::InsertAfter(GenTree* insertionPoint, GenTree* node1, GenTree* node2, GenTree* node3)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);
    assert(node3 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);
    assert(node3->gtNext == nullptr);
    assert(node3->gtPrev == nullptr);

    node1->gtNext = node2;

    node2->gtPrev = node1;
    node2->gtNext = node3;

    node3->gtPrev = node2;

    FinishInsertAfter(insertionPoint, node1, node3);
}

void LIR::Range::InsertAfter(GenTree* insertionPoint, GenTree* node1, GenTree* node2, GenTree* node3, GenTree* node4)
{
    assert(node1 != nullptr);
    assert(node2 != nullptr);
    assert(node3 != nullptr);
    assert(node4 != nullptr);

    assert(node1->gtNext == nullptr);
    assert(node1->gtPrev == nullptr);
    assert(node2->gtNext == nullptr);
    assert(node2->gtPrev == nullptr);
    assert(node3->gtNext == nullptr);
    assert(node3->gtPrev == nullptr);
    assert(node4->gtNext == nullptr);
    assert(node4->gtPrev == nullptr);

    node1->gtNext = node2;

    node2->gtPrev = node1;
    node2->gtNext = node3;

    node3->gtPrev = node2;
    node3->gtNext = node4;

    node4->gtPrev = node3;

    FinishInsertAfter(insertionPoint, node1, node4);
}

void LIR::Range::InsertAfter(GenTree* insertionPoint, Range&& range)
{
    assert(!range.IsEmpty());
    FinishInsertAfter(insertionPoint, range.m_firstNode, range.m_lastNode);
}

void LIR::Range::InsertAtEnd(Range&& range)
{
    InsertAfter(m_lastNode, std::move(range));
}

void LIR::Range::FinishInsertAfter(GenTree* insertionPoint, GenTree* first, GenTree* last)
{
    assert(first != nullptr);
    assert(last != nullptr);
    assert(first->gtPrev == nullptr);
    assert(last->gtNext == nullptr);

    if (insertionPoint == nullptr)
    {
        if (m_lastNode == nullptr)
        {
            m_lastNode = last;
        }
        else
        {
            assert(m_firstNode != nullptr);
            assert(m_firstNode->gtPrev == nullptr);
            m_firstNode->gtPrev = last;
            last->gtNext        = m_firstNode;
        }

        m_firstNode = first;
    }
    else
    {
        assert(Contains(insertionPoint));

        last->gtNext = insertionPoint->gtNext;

        if (last->gtNext == nullptr)
        {
            assert(insertionPoint == m_lastNode);
            m_lastNode = last;
        }
        else
        {
            last->gtNext->gtPrev = last;
        }

        first->gtPrev          = insertionPoint;
        insertionPoint->gtNext = first;
    }
}

void LIR::Range::Unlink(GenTree* node)
{
    assert(node != nullptr);
    assert(Contains(node));

    GenTree* prev = node->gtPrev;
    GenTree* next = node->gtNext;

    if (prev != nullptr)
    {
        prev->gtNext = next;
    }
    else
    {
        assert(node == m_firstNode);
        m_firstNode = next;
    }

    if (next != nullptr)
    {
        next->gtPrev = prev;
    }
    else
    {
        assert(node == m_lastNode);
        m_lastNode = prev;
    }

    node->gtPrev = nullptr;
    node->gtNext = nullptr;
}

void LIR::Range::Remove(GenTree* node, bool markOperandsUnused)
{
    if (markOperandsUnused)
    {
        node->VisitOperands([](GenTree* operand) {
            if (operand->IsValue())
            {
                operand->SetUnusedValue();
            }

            return GenTree::VisitResult::Continue;
        });
    }

    Unlink(node);
}

#ifdef DEBUG
static bool Precedes(GenTree* first, GenTree* other)
{
    assert(other != nullptr);

    for (GenTree* node = first->gtNext; node != nullptr; node = node->gtNext)
    {
        if (node == other)
        {
            return true;
        }
    }

    return false;
}
#endif // DEBUG

LIR::Range LIR::Range::Remove(GenTree* firstNode, GenTree* lastNode)
{
    assert(firstNode != nullptr);
    assert(lastNode != nullptr);
    assert(Contains(firstNode));
    assert((firstNode == lastNode) || Precedes(firstNode, lastNode));

    GenTree* prev = firstNode->gtPrev;
    GenTree* next = lastNode->gtNext;

    if (prev != nullptr)
    {
        prev->gtNext = next;
    }
    else
    {
        assert(firstNode == m_firstNode);
        m_firstNode = next;
    }

    if (next != nullptr)
    {
        next->gtPrev = prev;
    }
    else
    {
        assert(lastNode == m_lastNode);
        m_lastNode = prev;
    }

    firstNode->gtPrev = nullptr;
    lastNode->gtNext  = nullptr;

    return Range(firstNode, lastNode);
}

LIR::Range LIR::Range::Remove(ReadOnlyRange&& range)
{
    return Remove(range.m_firstNode, range.m_lastNode);
}

void LIR::Range::Delete(Compiler* compiler, BasicBlock* block, GenTree* node)
{
    assert(node != nullptr);
    assert((block == nullptr) == (compiler == nullptr));

    Unlink(node);
    DEBUG_DESTROY_NODE(node);
}

void LIR::Range::Delete(Compiler* compiler, BasicBlock* block, GenTree* firstNode, GenTree* lastNode)
{
    assert(firstNode != nullptr);
    assert(lastNode != nullptr);
    assert((block == nullptr) == (compiler == nullptr));

    Remove(firstNode, lastNode);

    assert(lastNode->gtNext == nullptr);

#ifdef DEBUG
    for (GenTree* node = firstNode; node != nullptr; node = node->gtNext)
    {
        DEBUG_DESTROY_NODE(node);
    }
#endif
}

void LIR::Range::Delete(Compiler* compiler, BasicBlock* block, ReadOnlyRange&& range)
{
    Delete(compiler, block, range.m_firstNode, range.m_lastNode);
}

bool LIR::Range::TryGetUse(GenTree* node, Use* use)
{
    assert(node != nullptr);
    assert(use != nullptr);
    assert(Contains(node));

    // Don't bother looking for uses of nodes that are not values.
    // If the node is the last node, we won't find a use (and we would
    // end up creating an illegal range if we tried).
    if (node->IsValue() && !node->IsUnusedValue() && (node != LastNode()))
    {
        for (GenTree* n : ReadOnlyRange(node->gtNext, m_lastNode))
        {
            GenTree** edge = n->FindUse(node);
            if (edge != nullptr)
            {
                *use = Use(*this, edge, n);
                return true;
            }
        }
    }

    *use = Use();
    return false;
}

// Finds the first leaf (in execution order) of an SDSU expression tree.
GenTree* LIR::Range::FindFirstTreeLeaf(GenTree* tree) const
{
    assert(tree != nullptr);

    tree->SetLIRMark();

    unsigned markCount = 1;
    GenTree* first     = tree;

    do
    {
        first->VisitOperands([&markCount](GenTree* operand) {
            operand->SetLIRMark();
            markCount++;

            return GenTree::VisitResult::Continue;
        });

        first->ClearLIRMark();

        if (--markCount != 0)
        {
            while (!first->HasLIRMark())
            {
                first = first->gtPrev;
            }
        }
    } while (markCount != 0);

    return first;
}

void LIR::Range::RemoveDeadTree(GenTree* tree)
{
    assert(!tree->HasAnySideEffect(GTF_SIDE_EFFECT));

    tree->SetLIRMark();

    unsigned markCount = 1;
    GenTree* firstNode = tree;
    GenTree* lastNode  = tree;

    for (;;)
    {
        if (firstNode->HasLIRMark())
        {
            firstNode->VisitOperands([&markCount](GenTree* operand) {
                if (!operand->HasAnySideEffect(GTF_SIDE_EFFECT))
                {
                    operand->SetLIRMark();
                    markCount++;
                }
                else
                {
                    operand->SetUnusedValue();
                }

                return GenTree::VisitResult::Continue;
            });

            if (lastNode == nullptr)
            {
                lastNode = firstNode;
            }

            if (--markCount == 0)
            {
                break;
            }
        }
        else if (lastNode != nullptr)
        {
            RemoveMarkedDeadRange(firstNode->gtNext, lastNode);
            lastNode = nullptr;
        }

        firstNode = firstNode->gtPrev;
    }

    if (lastNode != nullptr)
    {
        RemoveMarkedDeadRange(firstNode, lastNode);
    }
}

void LIR::Range::RemoveMarkedDeadRange(GenTree* first, GenTree* last)
{
#ifdef DEBUG
    for (GenTree* n : ReadOnlyRange(first, last))
    {
        assert(n->HasLIRMark() && !n->HasAnySideEffect(GTF_SIDE_EFFECT));
    }
#endif

    Remove(first, last);
}
#ifdef DEBUG

// For locals that can be enregistered, a use happens at the user's position, not where the use actually is.
// This means that we should not have any def of that same local between the use and the user, such a def
// would overwrite the value in the register associated with the use.
// Such defs do not normally appear in LIR that is generated from trees - those have a bunch of uses, other
// operation and finally a def, the root of the tree. Commas can introduce nested defs but those normally
// involve different locals (e.g. CSE created temporaries). Transform that happens during lowering could
// conceivably create such situations. In particular, removal of useless nodes (e.g. ADD x, 0) results in
// the use of x now happening later, at the ADD's user position.
// Locals that are not enregistered do not have this problem, they behave like any other loads - they'll
// define a register at their position and the register will be alive up to the user's position.
// Note that this has nothing to do with being a bozo and moving loads past interfering stores without checking,
// if you do that you're on your own. This is only about LSRA itself being a bozo and performing such moves
// implicitly when building RefPositions.
// Also note we don't know exactly at this point which locals can be enregistered. lvDoNotEnregister does
// means that the local won't be enregistered, but the opposite does not hold so we may see false positives.
// Even lvDoNotEnregister is not necessarily precise, later we could reset it and compute it based on the
// IR, since it's possible that code that previously caused lvDoNotEnregister to be set was removed as dead.
// This check should probably be done by LSRA itself.
class CheckRegCandidateLocalUseDefInterference
{
    const LIR::Range& range;
    const SmallHashTable<GenTree*, bool, 32U>& unusedDefs;
    SmallHashTable<LclVarDsc*, int, 32U>       pendingUses;

public:
    CheckRegCandidateLocalUseDefInterference(Compiler*         compiler,
                                             const LIR::Range& range,
                                             const SmallHashTable<GenTree*, bool, 32U>& unusedDefs)
        : range(range), unusedDefs(unusedDefs), pendingUses(compiler->getAllocator(CMK_DebugOnly))
    {
    }

    bool Check()
    {
        for (GenTree* node : range)
        {
            if (!node->isContained())
            {
                UseNodeOperands(node);
            }

            if (GenTreeLclLoad* use = node->IsLclLoad())
            {
                if (!use->GetLcl()->lvDoNotEnregister && !unusedDefs.Contains(node))
                {
                    int count = 0;
                    pendingUses.TryGetValue(use->GetLcl(), &count);
                    pendingUses.AddOrUpdate(use->GetLcl(), count + 1);
                }
            }
            else if (GenTreeLclStore* def = node->IsLclStore())
            {
                if (!def->GetLcl()->lvDoNotEnregister)
                {
                    assert(!pendingUses.Contains(def->GetLcl()));
                }
            }
        }

        return true;
    }

private:
    void UseNodeOperands(GenTree* node)
    {
        for (GenTree* operand : node->Operands())
        {
            assert(operand->IsLIR());

            if (operand->isContained())
            {
                UseNodeOperands(operand);
            }

            AliasSet::NodeInfo operandInfo(operand);

            if (GenTreeLclLoad* use = operand->IsLclLoad())
            {
                if (!use->GetLcl()->lvDoNotEnregister)
                {
                    int        count;
                    const bool removed = pendingUses.TryRemove(use->GetLcl(), &count);
                    assert(removed);

                    if (count > 1)
                    {
                        pendingUses.AddOrUpdate(use->GetLcl(), count - 1);
                    }
                }
            }
        }
    }
};

// This method checks the following properties:
// - Defs are singly-used
// - Uses follow defs
// - Uses are correctly linked into the block
// - Nodes that do not produce values are not used
// - Only LIR nodes are present in the block
// - If any phi nodes are present in the range, they precede all other
//   nodes
//
// The first four properties are verified by walking the range's LIR in execution order,
// inserting defs into a set as they are visited, and removing them as they are used. The
// different cases are distinguished only when an error is detected.
//
void LIR::Range::CheckLIR(Compiler* compiler, bool checkUnusedValues) const
{
    if (IsEmpty())
    {
        return;
    }

    // Check the gtNext/gtPrev links: (1) ensure there are no circularities, (2) ensure the gtPrev list is
    // precisely the inverse of the gtNext list.
    //
    // To detect circularity, use the "tortoise and hare" 2-pointer algorithm.

    GenTree* slowNode = FirstNode();
    assert(slowNode != nullptr); // because it's a non-empty range
    GenTree* fastNode1    = nullptr;
    GenTree* fastNode2    = slowNode;
    GenTree* prevSlowNode = nullptr;

    while (((fastNode1 = fastNode2->gtNext) != nullptr) && ((fastNode2 = fastNode1->gtNext) != nullptr))
    {
        if ((slowNode == fastNode1) || (slowNode == fastNode2))
        {
            assert(!"gtNext nodes have a circularity!");
        }

        assert(slowNode->gtPrev == prevSlowNode);
        prevSlowNode = slowNode;
        slowNode     = slowNode->gtNext;
        assert(slowNode != nullptr); // the fastNodes would have gone null first.
    }

    // If we get here, the list had no circularities, so either fastNode1 or fastNode2 must be nullptr.
    assert((fastNode1 == nullptr) || (fastNode2 == nullptr));

    // Need to check the rest of the gtPrev links.
    while (slowNode != nullptr)
    {
        assert(slowNode->gtPrev == prevSlowNode);
        prevSlowNode = slowNode;
        slowNode     = slowNode->gtNext;
    }

    SmallHashTable<GenTree*, bool, 32> unusedDefs(compiler->getAllocator(CMK_DebugOnly));
    GenTree* prev = nullptr;

    for (Iterator node = begin(), end = this->end(); node != end; prev = *node, ++node)
    {
        // Verify that the node is allowed in LIR.
        assert(node->IsLIR());

        // Some nodes should never be marked unused, as they must be contained in the backend.
        // These may be marked as unused during dead code elimination traversal, but they *must* be subsequently
        // removed.
        assert(!node->IsUnusedValue() || !node->OperIs(GT_FIELD_LIST, GT_INIT_VAL));

        // Verify that the REVERSE_OPS flag is not set. NOTE: if we ever decide to reuse the bit assigned to
        // GTF_REVERSE_OPS for an LIR-only flag we will need to move this check to the points at which we
        // insert nodes into an LIR range.
        assert(!node->IsReverseOps());

        // TODO: validate catch arg stores

        for (GenTree** useEdge : node->UseEdges())
        {
            GenTree* def = *useEdge;

            assert(!(checkUnusedValues && def->IsUnusedValue()) && "operands should never be marked as unused values");

            if (!def->IsValue())
            {
                // Stack arguments do not produce a value, but they are considered children of the call.
                // It may be useful to remove these from being call operands, but that may also impact
                // other code that relies on being able to reach all the operands from a call node.
                // The GT_NOP case is because sometimes we eliminate stack argument stores as dead, but
                // instead of removing them we replace with a NOP.
                // The argument of a JTRUE doesn't produce a value (just sets a flag).
                assert((node->OperIs(GT_CALL) && (def->OperIs(GT_ARG_STORE))) ||
                       (node->OperIs(GT_JTRUE) && def->TypeIs(TYP_VOID) && def->HasImplicitFlagsDef()));
                continue;
            }

            bool v;
            bool foundDef = unusedDefs.TryRemove(def, &v);
            if (!foundDef)
            {
                // First, scan backwards and look for a preceding use.
                for (GenTree* prev = *node; prev != nullptr; prev = prev->gtPrev)
                {
                    // TODO: dump the users and the def
                    GenTree** earlierUseEdge  = prev->FindUse(def);
                    bool      foundEarlierUse = (earlierUseEdge != nullptr) && (earlierUseEdge != useEdge);
                    assert(!foundEarlierUse && "found multiply-used LIR node");
                }

                // The def did not precede the use. Check to see if it exists in the block at all.
                for (GenTree* next = node->gtNext; next != nullptr; next = next->gtNext)
                {
                    // TODO: dump the user and the def
                    assert(next != def && "found def after use");
                }

                // The def might not be a node that produces a value.
                assert(def->IsValue() && "found use of a node that does not produce a value");

                // By this point, the only possibility is that the def is not threaded into the LIR sequence.
                assert(false && "found use of a node that is not in the LIR sequence");
            }
        }

        if (node->IsValue())
        {
            bool added = unusedDefs.AddOrUpdate(*node, true);
            assert(added);
        }
    }

    assert(prev == m_lastNode);

    // At this point the unusedDefs map should contain only unused values.
    if (checkUnusedValues)
    {
        for (auto kvp : unusedDefs)
        {
            GenTree* node = kvp.Key();
            assert(node->IsUnusedValue() && "found an unmarked unused value");
            assert(!node->isContained() && "a contained node should have a user");
        }
    }

    CheckRegCandidateLocalUseDefInterference check(compiler, *this, unusedDefs);
    assert(check.Check());
}

#endif // DEBUG

LIR::Range& LIR::AsRange(BasicBlock* block)
{
    return *static_cast<Range*>(block);
}

const LIR::Range& LIR::AsRange(const BasicBlock* block)
{
    return *static_cast<const Range*>(block);
}

void LIR::InsertBeforeTerminator(BasicBlock* block, LIR::Range&& range)
{
    LIR::Range& blockRange     = LIR::AsRange(block);
    GenTree*    insertionPoint = nullptr;

    if ((block->bbJumpKind == BBJ_COND) || (block->bbJumpKind == BBJ_SWITCH) || (block->bbJumpKind == BBJ_RETURN))
    {
        insertionPoint = blockRange.LastNode();
        assert(insertionPoint != nullptr);

#if DEBUG
        switch (block->bbJumpKind)
        {
        case BBJ_COND:
            assert(insertionPoint->OperIsConditionalJump());
            break;
        case BBJ_SWITCH:
            assert(insertionPoint->OperIs(GT_SWITCH, GT_SWITCH_TABLE));
            break;
        case BBJ_RETURN:
            assert(insertionPoint->OperIs(GT_RETURN, GT_JMP, GT_CALL));
            break;
        default:
            unreached();
        }
#endif
    }

    blockRange.InsertBefore(insertionPoint, std::move(range));
}

void LIR::InsertHelperCallBefore(Compiler* compiler, LIR::Range& range, GenTree* before, GenTreeCall* call)
{
    assert(call->IsHelperCall());

    const RegNum* argRegs;
    unsigned      argRegsCount;

    switch (call->GetHelperFunc())
    {
    case CORINFO_HELP_RNGCHKFAIL:
    case CORINFO_HELP_THROWDIVZERO:
    case CORINFO_HELP_OVERFLOW:
    case CORINFO_HELP_THROW_ARGUMENTEXCEPTION:
    case CORINFO_HELP_THROW_ARGUMENTOUTOFRANGEEXCEPTION:
        argRegs      = nullptr;
        argRegsCount = 0;
        break;
    case CORINFO_HELP_LLSH:
    case CORINFO_HELP_LRSH:
    case CORINFO_HELP_LRSZ:
#ifdef TARGET_X86
        argRegs = longShiftHelperArgRegs;
#else
        argRegs      = intArgRegs;
#endif
        argRegsCount = 3;
        break;
    case CORINFO_HELP_INIT_PINVOKE_FRAME:
#if defined(TARGET_X86) || defined(TARGET_ARM)
        argRegs      = initPInvokeFrameArgRegs;
        argRegsCount = 1;
#else
        argRegs      = intArgRegs;
        argRegsCount = 2;
#endif
        break;
    case CORINFO_HELP_JIT_PINVOKE_BEGIN:
        argRegs = intArgRegs;
#if defined(TARGET_X86) && !defined(UNIX_X86_ABI)
        argRegsCount = 2;
#else
        argRegsCount = 1;
#endif
        break;
    case CORINFO_HELP_JIT_PINVOKE_END:
        argRegs      = intArgRegs;
        argRegsCount = 1;
        break;
    default:
        unreached();
    }

    unsigned argCount = 0;

    for (GenTreeUse& use : call->Uses())
    {
        argCount++;
    }

    assert(argCount == argRegsCount);

    CallInfo* info = new (compiler, CMK_CallInfo) CallInfo(compiler, call, argCount);
    call->SetInfo(info);

    unsigned argNum = 0;

    for (GenTreeCall::Use& use : call->Uses())
    {
        GenTree* argNode = use.GetNode();

        assert(varTypeIsIntegralOrI(argNode->GetType()));

        range.InsertBefore(before, argNode);

        CallArgInfo* argInfo = new (compiler, CMK_CallInfo) CallArgInfo(&use, argNum);
        argInfo->SetArgType(argNode->GetType());
        argInfo->SetRegCount(1);
        argInfo->SetRegNum(0, argRegs[argNum++]);
        info->AddArg(argInfo);
    }

    range.InsertBefore(before, call);
}
