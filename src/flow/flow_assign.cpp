// src/flow/flow_assign.cpp
// Pure C++ - NO Rcpp dependencies, same rule as lap_types.h.

#include "flow_assign.h"

#include "flow_compile.h"
#include "flow_problem.h"

#include <cstddef>
#include <utility>
#include <vector>

namespace lap {

AssignmentFlow solve_assignment_flow(const CostOracle&  costs,
                                     const FlowOptions& opts) {
    AssignmentFlow out;
    out.match.assign(static_cast<std::size_t>(costs.nrow()), -1);

    CompiledDesign design = compile_one_to_one(costs, std::vector<CategoryConstraint>());
    FlowResult res = solve_min_cost_flow(design.problem, opts);

    // compile_one_to_one() emits exactly one block, and the block's own arcs
    // name their (i, j), so the matching is read off them without knowing
    // where among the arc ids they landed.
    const int64_t first = block_first_arc(design.problem, 0);
    for_each_block_arc(design.problem, 0, [&](int64_t k, int32_t i, int32_t j, double) {
        if (res.flow[first + k] <= 0) return;
        out.match[static_cast<std::size_t>(i)] = static_cast<int>(j);
    });

    // Every unit of flow crosses exactly one pair arc, so the flow placed is
    // the number of rows matched.
    out.n_matched = res.flow_sent;
    out.status    = res.status;
    out.potential = std::move(res.potential);
    return out;
}

}  // namespace lap
