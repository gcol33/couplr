// src/flow/flow_expand.cpp
// Structural validation and block expansion for the flow representation.
// Pure C++ - NO Rcpp dependencies, same rule as lap_types.h.
//
// These are the two things that happen to a FlowProblem before any arithmetic:
// validate() rejects a problem that is not a flow problem at all, and
// expand_blocks() turns the implicit bipartite blocks into the per-row arc
// store the solver walks: a column and a cost per pair arc, nothing more. The split matters because the two failures are of
// different kinds. A malformed problem is a programming error in a compiler and
// throws; a problem with no feasible flow is an answer, and the solver returns
// it with a status.

#include "flow_problem.h"
#include "flow_candidates.h"
#include "../core/lap_error.h"

#include <algorithm>
#include <limits>
#include <cmath>
#include <cstddef>
#include <string>
#include <utility>
#include <vector>

namespace lap {

namespace {

// Half-open range of node ids a block claims. Two blocks sharing a node id
// would silently alias two different (i, j) grids onto one node, which the
// solver cannot detect and the mapping back to row/column indices cannot undo.
struct NodeSpan {
    int64_t first = 0;
    int64_t last  = 0;  // exclusive
    int64_t block = 0;  // which block it came from, for the message

    bool empty() const { return last <= first; }
};

std::string arc_label(std::size_t a) {
    return "arc " + std::to_string(a);
}

// The two gates every block arc passes, and the only place they are written.
// admissible(i, j, c) is the source's own admissibility mask and the cost
// behind it, asked together; forbidden cells read as lap::BIG rather than Inf,
// so a cell can be admissible and still carry a cost the residual search cannot
// use. Returns false where the pair gets no arc, which is what makes a
// candidate set and an arc set different objects.
bool block_arc_cost(const BipartiteBlock& blk, int64_t i, int64_t j, double& cost) {
    const CostOracle& src = *blk.costs;
    double c = 0.0;
    if (!src.admissible(i, j, c)) return false;
    if (!std::isfinite(c)) return false;
    cost = c;
    return true;
}

// The structural checks a block owes before anything is emitted for it.
// validate() runs them too, on problems that are never expanded.
void check_block(const FlowProblem& prob, std::size_t b) {
    if (b >= prob.blocks.size()) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                            " outside [0, " + std::to_string(prob.blocks.size()) + ")");
    }
    const BipartiteBlock& blk = prob.blocks[b];
    if (blk.costs == nullptr) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                            " has no cost source");
    }
    if (blk.costs->nrow() < 0 || blk.costs->ncol() < 0) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                            " has negative dimensions");
    }
}

void check_budget(const FlowProblem& prob, int64_t adding) {
    if (adding > FLOW_MAX_EXPANDED_ARCS - prob.n_arcs()) {
        LAP_THROW_DIMENSION("FlowProblem: expanding the blocks needs more than " +
                            std::to_string(FLOW_MAX_EXPANDED_ARCS) + " arcs");
    }
}

// Emit one block's arcs. `cand` chooses which pairs are offered; nullptr
// offers the whole grid. Appends to block_arcs, so the caller has already
// established that this is the next block in order.
void expand_one_block(FlowProblem& prob, std::size_t b, const CandidateSet* cand) {
    const BipartiteBlock& blk = prob.blocks[b];
    const int64_t nr = blk.costs->nrow();
    const int64_t nc = blk.costs->ncol();

    auto store = std::make_shared<BlockArcs>();
    store->row_ptr.assign(static_cast<std::size_t>(nr) + 1u, 0);
    if (cand != nullptr) {
        store->col.reserve(static_cast<std::size_t>(cand->n_arcs()));
        store->cost.reserve(static_cast<std::size_t>(cand->n_arcs()));
    }

    double c = 0.0;
    for (int64_t i = 0; i < nr; ++i) {
        if (cand == nullptr) {
            for (int64_t j = 0; j < nc; ++j) {
                if (!block_arc_cost(blk, i, j, c)) continue;
                store->col.push_back(static_cast<int32_t>(j));
                store->cost.push_back(c);
            }
        } else {
            const int32_t* const last = cand->row_end(i);
            for (const int32_t* j = cand->row_begin(i); j != last; ++j) {
                if (!block_arc_cost(blk, i, *j, c)) continue;
                store->col.push_back(*j);
                store->cost.push_back(c);
            }
        }
        store->row_ptr[static_cast<std::size_t>(i) + 1u] = store->n_arcs();
    }
    store->col.shrink_to_fit();
    store->cost.shrink_to_fit();
    prob.block_arcs.push_back(std::move(store));
}

}  // namespace

void validate(const FlowProblem& prob) {
    const int64_t n_nodes = static_cast<int64_t>(prob.n_nodes);
    if (n_nodes < 0) {
        LAP_THROW_DIMENSION("FlowProblem: n_nodes is negative");
    }
    if (static_cast<int64_t>(prob.supply.size()) != n_nodes) {
        LAP_THROW_DIMENSION("FlowProblem: supply has " +
                            std::to_string(prob.supply.size()) +
                            " entries for " + std::to_string(n_nodes) + " nodes");
    }

    // Every unit that leaves a node enters another one, so the surpluses and
    // the deficits are the same total counted from both ends and the supplies
    // sum to zero. A problem violating this has no feasible flow for a reason
    // that is arithmetic rather than structural, so it is caught here instead
    // of being handed to the solver as an unsatisfiable demand.
    //
    // Accumulated in unsigned arithmetic, whose wraparound is defined, because
    // a signed overflow is undefined behaviour on exactly the oversized input
    // this check exists to reject. A nonzero total can only read as zero if it
    // is a multiple of 2^64, which no supply bounded by FLOW_INF_CAP reaches.
    unsigned long long balance = 0;
    for (const int64_t b : prob.supply) {
        balance += static_cast<unsigned long long>(b);
    }
    if (balance != 0ull) {
        LAP_THROW_DIMENSION("FlowProblem: supplies do not sum to zero");
    }

    for (std::size_t a = 0; a < prob.explicit_arcs.size(); ++a) {
        const FlowArc& arc = prob.explicit_arcs[a];
        if (arc.tail < 0 || static_cast<int64_t>(arc.tail) >= n_nodes) {
            LAP_THROW_DIMENSION("FlowProblem: " + arc_label(a) + " has tail " +
                                std::to_string(arc.tail) + " outside [0, " +
                                std::to_string(n_nodes) + ")");
        }
        if (arc.head < 0 || static_cast<int64_t>(arc.head) >= n_nodes) {
            LAP_THROW_DIMENSION("FlowProblem: " + arc_label(a) + " has head " +
                                std::to_string(arc.head) + " outside [0, " +
                                std::to_string(n_nodes) + ")");
        }
        if (arc.lower < 0) {
            LAP_THROW_DIMENSION("FlowProblem: " + arc_label(a) +
                                " has a negative lower bound");
        }
        if (arc.upper < arc.lower) {
            LAP_THROW_DIMENSION("FlowProblem: " + arc_label(a) + " has lower " +
                                std::to_string(arc.lower) + " above upper " +
                                std::to_string(arc.upper));
        }
        // A non-finite cost is not a forbidden arc. Forbidden is expressed by
        // omitting the arc, or by allowed(i, j) inside a block; an Inf or NaN
        // that reaches the residual search poisons a shortest-path distance
        // and then every potential derived from it.
        if (!std::isfinite(arc.cost)) {
            LAP_THROW_DIMENSION("FlowProblem: " + arc_label(a) +
                                " has a non-finite cost");
        }
    }

    std::vector<NodeSpan> spans;
    spans.reserve(prob.blocks.size() * 2u);
    for (std::size_t b = 0; b < prob.blocks.size(); ++b) {
        check_block(prob, b);
        const BipartiteBlock& blk = prob.blocks[b];
        const int64_t nr = blk.costs->nrow();
        const int64_t nc = blk.costs->ncol();
        if (blk.lower < 0 || blk.upper < blk.lower) {
            LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                                " has lower " + std::to_string(blk.lower) +
                                " above upper " + std::to_string(blk.upper));
        }
        if (blk.upper > 1) {
            LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                                " has upper " + std::to_string(blk.upper) +
                                ", and a block arc carries at most one unit");
        }
        if (blk.row_base < 0 || static_cast<int64_t>(blk.row_base) + nr > n_nodes) {
            LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                                " row nodes reach outside [0, " +
                                std::to_string(n_nodes) + ")");
        }
        if (blk.col_base < 0 || static_cast<int64_t>(blk.col_base) + nc > n_nodes) {
            LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) +
                                " column nodes reach outside [0, " +
                                std::to_string(n_nodes) + ")");
        }
        spans.push_back(NodeSpan{blk.row_base, blk.row_base + nr,
                                 static_cast<int64_t>(b)});
        spans.push_back(NodeSpan{blk.col_base, blk.col_base + nc,
                                 static_cast<int64_t>(b)});
    }

    // Sorted by start, an overlap can only be between neighbours, so the check
    // is O(B log B) rather than the quadratic sweep a blocked design with one
    // block per stratum would make expensive.
    spans.erase(std::remove_if(spans.begin(), spans.end(),
                               [](const NodeSpan& s) { return s.empty(); }),
                spans.end());
    std::sort(spans.begin(), spans.end(),
              [](const NodeSpan& x, const NodeSpan& y) {
                  return x.first < y.first;
              });
    for (std::size_t k = 1; k < spans.size(); ++k) {
        if (spans[k].first < spans[k - 1].last) {
            LAP_THROW_DIMENSION("FlowProblem: blocks " +
                                std::to_string(spans[k - 1].block) + " and " +
                                std::to_string(spans[k].block) +
                                " claim overlapping node ranges");
        }
    }

    if (!prob.warm_potential.empty() &&
        static_cast<int64_t>(prob.warm_potential.size()) != n_nodes) {
        LAP_THROW_DIMENSION("FlowProblem: warm_potential has " +
                            std::to_string(prob.warm_potential.size()) +
                            " entries for " + std::to_string(n_nodes) + " nodes");
    }

    // warm_flow is aligned to the arc array as it stands after expansion, so it
    // is only checkable once the arc array is final: either the blocks are
    // already expanded, or there were none to expand. Otherwise the solver
    // rechecks it after expand_blocks().
    if (!prob.warm_flow.empty() && (prob.expanded || prob.blocks.empty()) &&
        (prob.warm_flow.n_explicit() != static_cast<int64_t>(prob.explicit_arcs.size()) ||
         prob.warm_flow.n_block() != prob.n_block_arcs())) {
        LAP_THROW_DIMENSION("FlowProblem: warm_flow has " +
                            std::to_string(prob.warm_flow.size()) +
                            " entries for " + std::to_string(prob.n_arcs()) +
                            " arcs");
    }
}

void expand_blocks(FlowProblem& prob) {
    if (prob.expanded) return;

    // Blocks already carrying a range were expanded over a candidate set and
    // keep the arcs they have; only the rest are expanded here.
    const std::size_t first = prob.block_arcs.size();
    if (first > prob.blocks.size()) {
        LAP_THROW_DIMENSION("FlowProblem: " + std::to_string(first) +
                            " block ranges recorded for " +
                            std::to_string(prob.blocks.size()) + " blocks");
    }

    // The whole expansion is counted before a single arc is appended. Emitting
    // first and discovering the size later means the failure mode is a machine
    // in swap rather than an error a caller can act on, and the count that
    // matters is the dense one: a source may admit every pair.
    int64_t budget = prob.n_arcs();
    for (std::size_t b = first; b < prob.blocks.size(); ++b) {
        check_block(prob, b);
        const int64_t nr = prob.blocks[b].costs->nrow();
        const int64_t nc = prob.blocks[b].costs->ncol();
        if (nr > 0 && nc > (FLOW_MAX_EXPANDED_ARCS - budget) / nr) {
            LAP_THROW_DIMENSION("FlowProblem: expanding the blocks needs more "
                                "than " + std::to_string(FLOW_MAX_EXPANDED_ARCS) +
                                " arcs");
        }
        budget += nr * nc;
    }

    prob.block_arcs.reserve(prob.blocks.size());
    for (std::size_t b = first; b < prob.blocks.size(); ++b) {
        expand_one_block(prob, b, nullptr);
    }

    prob.expanded = true;
}

void expand_block_subset(FlowProblem& prob, int32_t block, const CandidateSet& cand) {
    if (prob.expanded) {
        LAP_THROW_DIMENSION("FlowProblem: the problem is already expanded; "
                            "add_block_arcs() grows an expanded block");
    }
    const std::size_t b = static_cast<std::size_t>(block);
    if (block < 0) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(block) +
                            " is negative");
    }
    check_block(prob, b);
    if (b != prob.block_arcs.size()) {
        LAP_THROW_DIMENSION("FlowProblem: blocks expand in index order; block " +
                            std::to_string(b) + " comes after block " +
                            std::to_string(prob.block_arcs.size()));
    }

    const BipartiteBlock& blk = prob.blocks[b];
    if (cand.nrow() != blk.costs->nrow() || cand.ncol() != blk.costs->ncol()) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(b) + " is " +
                            std::to_string(blk.costs->nrow()) + " by " +
                            std::to_string(blk.costs->ncol()) +
                            " and its candidate set is " +
                            std::to_string(cand.nrow()) + " by " +
                            std::to_string(cand.ncol()));
    }
    check_budget(prob, cand.n_arcs());

    expand_one_block(prob, b, &cand);

    if (prob.block_arcs.size() == prob.blocks.size()) prob.expanded = true;
}

namespace {

using PairList = std::vector<std::pair<int32_t, int32_t>>;

// One array of a block after the pairs `fresh`, ascending by (i, j), have
// joined it: each row's old entries and its fresh ones in column order, an old
// entry before a fresh one on the same column. `old_value(k)` reads old
// position k, `fresh_value(f)` fresh entry f. Every array of the block is
// merged by the same decisions, so they stay aligned.
template <class T, class OldValue, class FreshValue>
std::vector<T> merged(const BlockArcs& old, const PairList& fresh,
                      OldValue old_value, FreshValue fresh_value) {
    std::vector<T> out;
    out.reserve(static_cast<std::size_t>(old.n_arcs()) + fresh.size());
    std::size_t f = 0;
    const int64_t nr = old.nrow();
    for (int64_t i = 0; i < nr; ++i) {
        int64_t k = old.row_ptr[static_cast<std::size_t>(i)];
        const int64_t ke = old.row_ptr[static_cast<std::size_t>(i) + 1u];
        for (;;) {
            const bool fresh_here = f < fresh.size() && fresh[f].first == i;
            if (k < ke && !(fresh_here && fresh[f].second < old.col[static_cast<std::size_t>(k)])) {
                out.push_back(old_value(k++));
            } else if (fresh_here) {
                out.push_back(fresh_value(f++));
            } else {
                break;
            }
        }
    }
    return out;
}

}  // namespace

int64_t add_block_arcs(FlowProblem& prob, int32_t block,
                       const std::vector<std::pair<int32_t, int32_t>>& new_pairs) {
    if (!prob.expanded) {
        LAP_THROW_DIMENSION("FlowProblem: the problem is not expanded; "
                            "expand_blocks() or expand_block_subset() comes first");
    }
    const std::size_t b = static_cast<std::size_t>(block);
    if (block < 0) {
        LAP_THROW_DIMENSION("FlowProblem: block " + std::to_string(block) +
                            " is negative");
    }
    check_block(prob, b);

    // Alignment is checked before the block grows, so a warm start that was
    // already stale is named as stale rather than as one arc short.
    const bool warm = !prob.warm_flow.empty();
    if (warm && (prob.warm_flow.n_explicit() !=
                     static_cast<int64_t>(prob.explicit_arcs.size()) ||
                 prob.warm_flow.n_block() != prob.n_block_arcs())) {
        LAP_THROW_DIMENSION("FlowProblem: warm_flow has " +
                            std::to_string(prob.warm_flow.size()) +
                            " entries for " + std::to_string(prob.n_arcs()) +
                            " arcs");
    }

    const BipartiteBlock& blk = prob.blocks[b];
    const int64_t nr = blk.costs->nrow();
    const int64_t nc = blk.costs->ncol();

    // The pairs that become arcs, ascending by (i, j), and their costs. A
    // caller's pairs are taken as they are when they already are that, which is
    // what a candidate set hands over: the arcs are then the only copy made.
    std::vector<double> fresh_cost;
    fresh_cost.reserve(new_pairs.size());
    bool as_given = true;
    double c = 0.0;
    for (std::size_t q = 0; q < new_pairs.size(); ++q) {
        const std::pair<int32_t, int32_t>& p = new_pairs[q];
        if (p.first < 0 || p.first >= nr || p.second < 0 || p.second >= nc) {
            LAP_THROW_DIMENSION("FlowProblem: pair (" + std::to_string(p.first) +
                                ", " + std::to_string(p.second) +
                                ") is outside block " + std::to_string(b) +
                                ", which is " + std::to_string(nr) + " by " +
                                std::to_string(nc));
        }
        if (q > 0 && new_pairs[q] < new_pairs[q - 1]) as_given = false;
        if (block_arc_cost(blk, p.first, p.second, c)) {
            fresh_cost.push_back(c);
        } else {
            fresh_cost.push_back(std::numeric_limits<double>::quiet_NaN());
            as_given = false;
        }
    }
    PairList kept;
    if (!as_given) {
        std::vector<std::size_t> order;
        for (std::size_t q = 0; q < new_pairs.size(); ++q) {
            if (!std::isnan(fresh_cost[q])) order.push_back(q);
        }
        std::stable_sort(order.begin(), order.end(), [&](std::size_t x, std::size_t y) {
            return new_pairs[x] < new_pairs[y];
        });
        std::vector<double> sorted_cost;
        sorted_cost.reserve(order.size());
        kept.reserve(order.size());
        for (const std::size_t q : order) {
            kept.push_back(new_pairs[q]);
            sorted_cost.push_back(fresh_cost[q]);
        }
        fresh_cost.swap(sorted_cost);
    }
    const PairList& fresh = as_given ? new_pairs : kept;
    if (fresh.empty()) return 0;
    check_budget(prob, static_cast<int64_t>(fresh.size()));

    // The warm flow first, while the block still has its old order: the arcs
    // before this block and after it keep their bytes, and this block's merge
    // like its columns, each new arc at the block's lower bound.
    const BlockArcs& old = *prob.block_arcs[b];
    if (warm) {
        const std::vector<uint8_t>& bytes = prob.warm_flow.block_part();
        const std::size_t before = static_cast<std::size_t>(
            block_first_arc(prob, b) - static_cast<int64_t>(prob.explicit_arcs.size()));
        const std::size_t span = static_cast<std::size_t>(old.n_arcs());
        const uint8_t lower = static_cast<uint8_t>(blk.lower);
        std::vector<uint8_t> mid = merged<uint8_t>(
            old, fresh, [&](int64_t k) { return bytes[before + static_cast<std::size_t>(k)]; },
            [&](std::size_t) { return lower; });
        std::vector<uint8_t> grown_bytes;
        grown_bytes.reserve(bytes.size() + fresh.size());
        grown_bytes.insert(grown_bytes.end(), bytes.begin(),
                           bytes.begin() + static_cast<std::ptrdiff_t>(before));
        grown_bytes.insert(grown_bytes.end(), mid.begin(), mid.end());
        grown_bytes.insert(grown_bytes.end(),
                           bytes.begin() + static_cast<std::ptrdiff_t>(before + span),
                           bytes.end());
        prob.warm_flow.block_part().swap(grown_bytes);
    }

    // Then the block, one array at a time. A block no copy shares is grown in
    // place, so the old and the new copy of an array overlap one array at a
    // time; a shared one is left as the copies saw it.
    std::vector<double> cost = merged<double>(
        old, fresh, [&](int64_t k) { return old.cost[static_cast<std::size_t>(k)]; },
        [&](std::size_t f) { return fresh_cost[f]; });
    std::vector<double>().swap(fresh_cost);
    std::vector<int64_t> row_ptr(static_cast<std::size_t>(nr) + 1u, 0);
    {
        std::size_t f = 0;
        for (int64_t i = 0; i < nr; ++i) {
            while (f < fresh.size() && fresh[f].first == i) ++f;
            row_ptr[static_cast<std::size_t>(i) + 1u] =
                old.row_ptr[static_cast<std::size_t>(i) + 1u] + static_cast<int64_t>(f);
        }
    }
    if (prob.block_arcs[b].use_count() == 1) {
        BlockArcs& own = const_cast<BlockArcs&>(old);
        own.cost.swap(cost);
        std::vector<double>().swap(cost);
        std::vector<int32_t> col = merged<int32_t>(
            own, fresh, [&](int64_t k) { return own.col[static_cast<std::size_t>(k)]; },
            [&](std::size_t f) { return fresh[f].second; });
        own.col.swap(col);
        own.row_ptr.swap(row_ptr);
    } else {
        auto grown = std::make_shared<BlockArcs>();
        grown->col = merged<int32_t>(
            old, fresh, [&](int64_t k) { return old.col[static_cast<std::size_t>(k)]; },
            [&](std::size_t f) { return fresh[f].second; });
        grown->cost.swap(cost);
        grown->row_ptr.swap(row_ptr);
        prob.block_arcs[b] = std::move(grown);
    }

    return static_cast<int64_t>(fresh.size());
}

}  // namespace lap
