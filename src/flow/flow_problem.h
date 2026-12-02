// src/flow/flow_problem.h
// The one internal representation every matching design compiles into.
// Pure C++ types - NO Rcpp dependencies, same rule as lap_types.h.
//
// A design is a min-cost flow problem:
//
//     min  sum_a cost(a) * f(a)
//     s.t. sum_{a out of v} f(a) - sum_{a into v} f(a) = supply(v)   for every node v
//          lower(a) <= f(a) <= upper(a)                              for every arc a
//
// Capacities are integral. Every matching design has integral capacities, and
// integrality is what makes the flow certificate exact rather than
// tolerance-bound: a fractional flow can satisfy complementary slackness to
// within a tolerance without corresponding to any matching. int64_t rather
// than int for the same reason flat_index() is 64-bit -- the package's own
// vignettes reach n = 50,000, where a capacity summed over rows overflows int.
//
// Costs are double and are sign-adjusted by the caller. A maximization instance
// is compiled by negating the costs, exactly as lap_certify.h requires, which is
// why nothing here takes a `maximize` flag.
//
// Node layout is one convention for every compiler in flow_compile.h:
//
//     0                        auxiliary source; potentials are normalized so
//                              pi[0] == 0
//     1                        auxiliary sink
//     2 .. 2+nr-1              row nodes    (treated units, group centres)
//     2+nr .. 2+nr+nc-1        column nodes (control units)
//     2+nr+nc ..               design-specific: category nodes for fine
//                              balance, stratum nodes for exact matching
//
// Four incompatible node numberings are in use across the solvers this replaces
// (csflow, cycle_cancel, full_matching and network_simplex each invented their
// own). Fixing one here is what lets a certificate, a warm start and a dual
// mapping be written once.
#pragma once

#include "flow_oracle.h"
#include "../core/lap_error.h"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <memory>
#include <string>
#include <utility>
#include <vector>

namespace lap {

// Stands in for an unbounded arc. Not int64_t's maximum: capacities are summed
// when a node's throughput is bounded and when the auxiliary source's supply is
// derived, and a sentinel that saturates on the first addition turns an
// unbounded arc into a negative one.
constexpr int64_t FLOW_INF_CAP = std::numeric_limits<int64_t>::max() / 4;

// The two reserved nodes and the first row node of the layout above. Every
// compiler places its nodes from here, and every reader of a solved problem --
// the certificate, the dual mapping, a warm start -- finds them here.
constexpr int32_t FLOW_SOURCE    = 0;
constexpr int32_t FLOW_SINK      = 1;
constexpr int32_t FLOW_FIRST_ROW = 2;

struct FlowArc {
    int32_t tail  = -1;
    int32_t head  = -1;
    int64_t lower = 0;
    int64_t upper = FLOW_INF_CAP;
    double  cost  = 0.0;

    FlowArc() = default;
    FlowArc(int32_t tail_, int32_t head_, int64_t lower_, int64_t upper_, double cost_)
        : tail(tail_), head(head_), lower(lower_), upper(upper_), cost(cost_) {}
};

// A block of arcs backed by a cost source instead of stored one by one: the
// pair (i, j) is an arc from node row_base + i to node col_base + j, costing
// costs->at(i, j), present only where costs->allowed(i, j).
//
// A block arc carries at most one unit, which is what a pair of units is in
// every design: lower and upper lie in [0, 1], and validate() refuses a block
// whose bounds leave it. That is what lets a block arc's flow be one byte.
struct BipartiteBlock {
    int32_t           row_base = 0;
    int32_t           col_base = 0;
    int64_t           lower    = 0;
    int64_t           upper    = 1;
    const CostOracle* costs    = nullptr;  // not owned
};

// The arcs a block was expanded into, held by row rather than one record per
// arc. Row i's arcs are positions row_ptr[i] .. row_ptr[i + 1] of `col` and
// `cost`, in ascending column order, and every arc's tail, head and bounds
// come from the block. A restricted master holds most of its arcs here, so
// this is what a stored pair costs: a column index and a cost.
struct BlockArcs {
    std::vector<int64_t> row_ptr;  // nrow + 1 offsets
    std::vector<int32_t> col;      // per arc, the column within the block
    std::vector<double>  cost;     // per arc

    int64_t n_arcs() const { return static_cast<int64_t>(col.size()); }
    int64_t nrow() const {
        return row_ptr.empty() ? 0 : static_cast<int64_t>(row_ptr.size()) - 1;
    }

    // The row position k belongs to.
    int32_t row_of(int64_t k) const {
        const auto it = std::upper_bound(row_ptr.begin(), row_ptr.end(), k);
        return static_cast<int32_t>((it - row_ptr.begin()) - 1);
    }
};

// A flow on every arc of a problem, indexed by arc id: an integer per explicit
// arc and one byte per block arc. Arc ids put the explicit arcs first and the
// expanded blocks after them in block order, so the two parts are one id
// range each.
class FlowVector {
public:
    FlowVector() = default;
    FlowVector(int64_t n_explicit, int64_t n_block)
        : explicit_(static_cast<std::size_t>(n_explicit), 0),
          block_(static_cast<std::size_t>(n_block), 0) {}

    int64_t size() const {
        return static_cast<int64_t>(explicit_.size() + block_.size());
    }
    bool empty() const { return explicit_.empty() && block_.empty(); }
    int64_t n_explicit() const { return static_cast<int64_t>(explicit_.size()); }
    int64_t n_block() const { return static_cast<int64_t>(block_.size()); }

    int64_t operator[](int64_t a) const {
        const int64_t e = n_explicit();
        return a < e ? explicit_[static_cast<std::size_t>(a)]
                     : static_cast<int64_t>(block_[static_cast<std::size_t>(a - e)]);
    }

    // A block arc holds a value between 0 and 255, so that a flow handed in for
    // checking can carry the value a certificate then refuses; the solver only
    // ever writes 0 or 1 there.
    void set(int64_t a, int64_t v) {
        const int64_t e = n_explicit();
        if (a < e) {
            explicit_[static_cast<std::size_t>(a)] = v;
            return;
        }
        if (v < 0 || v > 255) {
            LAP_THROW_DIMENSION("FlowVector: " + std::to_string(v) + " on block arc " +
                                std::to_string(a) + ", which holds 0 to 255");
        }
        block_[static_cast<std::size_t>(a - e)] = static_cast<uint8_t>(v);
    }
    void add(int64_t a, int64_t dv) { set(a, (*this)[a] + dv); }

    void clear() {
        explicit_.clear();
        block_.clear();
    }

    std::vector<int64_t>& explicit_part() { return explicit_; }
    const std::vector<int64_t>& explicit_part() const { return explicit_; }
    std::vector<uint8_t>& block_part() { return block_; }
    const std::vector<uint8_t>& block_part() const { return block_; }

    bool operator==(const FlowVector& o) const {
        return explicit_ == o.explicit_ && block_ == o.block_;
    }
    bool operator!=(const FlowVector& o) const { return !(*this == o); }

private:
    std::vector<int64_t> explicit_;
    std::vector<uint8_t> block_;
};

struct FlowProblem {
    int32_t              n_nodes = 0;
    std::vector<int64_t> supply;            // signed, size n_nodes, sums to zero

    // Arcs stored one by one: the source, sink, category and bypass arcs a
    // compiler emits. They take ids [0, explicit_arcs.size()).
    std::vector<FlowArc> explicit_arcs;
    std::vector<BipartiteBlock> blocks;

    // Filled by expand_blocks() or expand_block_subset(), one per expanded
    // block, in block order; their arcs take the ids after the explicit ones.
    // Copies of a problem share them, and a block that grows is replaced
    // rather than changed in place, so a copy keeps the arcs it was made with.
    std::vector<std::shared_ptr<const BlockArcs>> block_arcs;
    bool expanded = false;

    // Warm start, both optional. Empty means cold. warm_flow is aligned to the
    // arc ids after expansion, so a warm start carried across an expansion has
    // to be supplied after it.
    FlowVector           warm_flow;
    std::vector<double>  warm_potential;

    int64_t n_block_arcs() const {
        int64_t n = 0;
        for (const auto& b : block_arcs) n += b->n_arcs();
        return n;
    }
    int64_t n_arcs() const {
        return static_cast<int64_t>(explicit_arcs.size()) + n_block_arcs();
    }
    bool empty() const {
        return n_nodes == 0 || (explicit_arcs.empty() && blocks.empty());
    }
};

// The id of block b's first arc.
inline int64_t block_first_arc(const FlowProblem& prob, std::size_t b) {
    int64_t first = static_cast<int64_t>(prob.explicit_arcs.size());
    for (std::size_t k = 0; k < b; ++k) first += prob.block_arcs[k]->n_arcs();
    return first;
}

// A zero flow shaped to the problem's arcs.
inline FlowVector zero_flow(const FlowProblem& prob) {
    return FlowVector(static_cast<int64_t>(prob.explicit_arcs.size()), prob.n_block_arcs());
}

// The arc behind block b's position k.
inline FlowArc block_arc(const FlowProblem& prob, std::size_t b, int64_t k) {
    const BipartiteBlock& blk = prob.blocks[b];
    const BlockArcs& s = *prob.block_arcs[b];
    return FlowArc(blk.row_base + s.row_of(k),
                   blk.col_base + s.col[static_cast<std::size_t>(k)],
                   blk.lower, blk.upper, s.cost[static_cast<std::size_t>(k)]);
}

// The arc with id a, built from its block when it is a block arc.
inline FlowArc arc_at(const FlowProblem& prob, int64_t a) {
    const int64_t e = static_cast<int64_t>(prob.explicit_arcs.size());
    if (a < e) return prob.explicit_arcs[static_cast<std::size_t>(a)];
    int64_t k = a - e;
    for (std::size_t b = 0; b < prob.block_arcs.size(); ++b) {
        const int64_t n = prob.block_arcs[b]->n_arcs();
        if (k < n) return block_arc(prob, b, k);
        k -= n;
    }
    LAP_THROW_DIMENSION("FlowProblem: arc " + std::to_string(a) + " outside [0, " +
                        std::to_string(prob.n_arcs()) + ")");
}

// Every arc in id order, as f(a, arc). A block arc is built on the way past,
// so a pass over all arcs costs no storage per arc.
template <class F>
void for_each_arc(const FlowProblem& prob, F&& f) {
    int64_t a = 0;
    for (const FlowArc& arc : prob.explicit_arcs) f(a++, arc);
    for (std::size_t b = 0; b < prob.block_arcs.size(); ++b) {
        const BipartiteBlock& blk = prob.blocks[b];
        const BlockArcs& s = *prob.block_arcs[b];
        const int64_t nr = s.nrow();
        for (int64_t i = 0; i < nr; ++i) {
            const int32_t tail = static_cast<int32_t>(blk.row_base + i);
            const int64_t end = s.row_ptr[static_cast<std::size_t>(i) + 1u];
            for (int64_t k = s.row_ptr[static_cast<std::size_t>(i)]; k < end; ++k) {
                const FlowArc arc(tail, blk.col_base + s.col[static_cast<std::size_t>(k)],
                                  blk.lower, blk.upper, s.cost[static_cast<std::size_t>(k)]);
                f(a++, arc);
            }
        }
    }
}

// Every arc of block b, as f(k, i, j, cost) with k its position, i and j its
// row and column within the block.
template <class F>
void for_each_block_arc(const FlowProblem& prob, std::size_t b, F&& f) {
    const BlockArcs& s = *prob.block_arcs[b];
    const int64_t nr = s.nrow();
    for (int64_t i = 0; i < nr; ++i) {
        const int64_t end = s.row_ptr[static_cast<std::size_t>(i) + 1u];
        for (int64_t k = s.row_ptr[static_cast<std::size_t>(i)]; k < end; ++k) {
            f(k, static_cast<int32_t>(i), s.col[static_cast<std::size_t>(k)],
              s.cost[static_cast<std::size_t>(k)]);
        }
    }
}

// Structural checks, run at the top of the solver. Throws
// lap::DimensionException on a malformed problem.
//
// An infeasible problem is not malformed. A supply no arc can carry, a lower
// bound no capacity can meet, a disconnected demand: all of those are solver
// statuses with a witness, not throws.
void validate(const FlowProblem& prob);

// Turn every block into explicit arcs, skipping pairs the source forbids, and
// record the arc range and the (i, j) behind each emitted arc.
//
// Idempotent: a second call on an expanded problem does nothing. Throws
// lap::DimensionException rather than allocating past FLOW_MAX_EXPANDED_ARCS,
// because the failure mode of the alternative is a machine in swap rather than
// an error a caller can act on.
//
// Blocks are expanded in index order and a block already carrying its arcs is
// left alone, so a problem whose first blocks were expanded
// over a candidate set finishes here with the rest expanded in full.
constexpr int64_t FLOW_MAX_EXPANDED_ARCS = static_cast<int64_t>(1) << 31;

void expand_blocks(FlowProblem& prob);

class CandidateSet;

// Expand one block over a candidate set instead of over its whole grid. The
// same two gates apply, so a candidate pair the source forbids gets no arc, and
// the (i, j) behind each emitted arc is recorded exactly as the full expansion
// records it: every reader of a solved flow works unchanged.
//
// Blocks expand in index order, so `block` must be the next unexpanded one, and
// the problem is expanded once the last block has been done. Throws
// lap::DimensionException on an out-of-order block, on a problem already
// expanded, and on a candidate set whose shape is not the block's.
void expand_block_subset(FlowProblem& prob, int32_t block, const CandidateSet& cand);

// Add arcs for `new_pairs` to a block of an already expanded problem, skipping
// any the source forbids, and return how many arcs that came to.
//
// Each new arc joins its row in column order, so the block stays held by row
// and the ids of the arcs after it move up. When warm_flow is present it moves
// in step, each new arc entering at its lower bound, which is the whole
// warm-start contract: an arc the incumbent potentials price below zero is
// pushed to its upper bound by the solver's slackness repair, and the
// augmentation loop repairs the conservation that breaks.
//
// Membership is the candidate set's question, not this function's. Offering a
// pair the block already carries produces a second arc for it, priced the same
// and free to carry flow of its own, so a block whose columns admit more than
// one unit can place the pair twice.
int64_t add_block_arcs(FlowProblem& prob, int32_t block,
                       const std::vector<std::pair<int32_t, int32_t>>& new_pairs);

}  // namespace lap
