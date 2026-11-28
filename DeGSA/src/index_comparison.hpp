#pragma once

#include "ids.hpp"
#include <optional>

namespace {
class IndexComparison {
    z3::context ctx;
    z3::solver solver{ctx};
    bool rightOccurrence = false;
    bool separateGlobals = false;

    using Term = std::optional<z3::expr>;

    z3::check_result check(const z3::expr& assumption) {
        z3::expr_vector assumptions(ctx);
        assumptions.push_back(assumption);
        return solver.check(assumptions);
    }

    // An uninterpreted function models the contents of each base at each rank.
    // Repeated reads at equal addresses share a value, regardless of the import
    // that wrote it. Keep scalar values in the same declaration-based namespace.
    Term value(Identifier* id, z3::expr_vector suffix) {
        if (!id) return {};
        if (auto indexed = dynamic_cast<IndexedDFName*>(id)) {
            z3::expr_vector args(ctx);
            for (auto index : indexed->getExpressionsVector()) {
                auto term = translate(index);
                if (!term) return {};
                args.push_back(*term);
            }
            for (auto term : suffix) args.push_back(term);
            return value(indexed->getBase(), args);
        }
        if (auto ref = id->getReference()) {
            if (suffix.empty()) return translate(ref);
            return value(ref->getAsIdentifier(), suffix);
        }
        auto symbol = std::format("id_{}_{}", static_cast<const void*>(id), suffix.size());
        // Different access sites can execute in different iterations. Scalars and
        // maps declared outside loops still denote the same single-assignment DF.
        if (rightOccurrence) {
            bool separate = separateGlobals;
            for (auto v = id->getVertex(); v && !separate; v = v->getParent())
                separate = v->getVertexType() == forVF || v->getVertexType() == whileVF;
            if (separate) symbol += "_right";
        }
        if (!suffix.empty()) {
            z3::sort_vector domain(ctx);
            for (unsigned i = 0; i < suffix.size(); ++i) domain.push_back(ctx.int_sort());
            return ctx.function(symbol.c_str(), domain, ctx.int_sort())(suffix);
        }
        if (id->getValueType() == realType || id->getValueType() == stringType) return {};
        return ctx.int_const(symbol.c_str());
    }

    Term translate(Expression* expression) {
        if (!expression) return {};
        auto type = expression->getExpressionType();
        if (type == intNode) return ctx.int_val(expression->getConstant().c_str());
        if (type == identifierNode) return value(expression->getAsIdentifier(), z3::expr_vector(ctx));
        auto left = translate(expression->leftOperand());
        if (!left) return {};
        if (type == intCastNode) return left;
        auto right = translate(expression->rightOperand());
        if (!right) return {};
        auto a = *left, b = *right;
        auto integer = [&](const z3::expr& predicate) {
            return z3::ite(predicate, ctx.int_val(1), ctx.int_val(0));
        };
        switch (type) {
            case addNode: return a + b;
            case subtractNode: return a - b;
            case multiplyNode: return a * b;
            case divideNode:
            case modulusNode: {
                // LuNA integer division truncates toward zero. Only prove
                // properties when the denominator is known to be nonzero.
                if (check(b == 0) != z3::unsat) return {};
                auto magnitude = z3::ite(a < 0, -a, a) / z3::ite(b < 0, -b, b);
                auto quotient = z3::ite((a < 0) != (b < 0), -magnitude, magnitude);
                return type == divideNode ? quotient : a - b * quotient;
            }
            case greaterNode: return integer(a > b);
            case greaterOrEqualNode: return integer(a >= b);
            case lesserNode: return integer(a < b);
            case lesserOrEqualNode: return integer(a <= b);
            case equalNode: return integer(a == b);
            case nonEqualNode: return integer(a != b);
            case andNode: return integer((a != 0) && (b != 0));
            case orNode: return integer((a != 0) || (b != 0));
            default: return {};
        }
    }

    void assumeEnclosingFacts(const Vertex* site) {
        // The parent's body facts already include all enclosing operators.
        // A condition or loop border is evaluated before entering its own body.
        if (!site || !site->getParent()) return;
        for (auto fact : site->getParent()->getBodyFacts()) {
            auto left = translate(fact->_left);
            auto right = translate(fact->_right);
            if (!left || !right) continue;
            switch (fact->_type) {
                case nonEqualNode: solver.add(*left != *right); break;
                case greaterNode: solver.add(*left > *right); break;
                case greaterOrEqualNode: solver.add(*left >= *right); break;
                case lesserOrEqualNode: solver.add(*left <= *right); break;
                default: break;
            }
        }
    }

public:
    ExpressionEquality compare(const std::vector<Expression*>& left,
                               const std::vector<Expression*>& right,
                               const Vertex* leftSite, const Vertex* rightSite) {
        solver.set("timeout", 1000u);
        assumeEnclosingFacts(leftSite);
        solver.push();
        rightOccurrence = leftSite != rightSite;
        assumeEnclosingFacts(rightSite);
        // In mutually exclusive scopes, compare the possible addresses in each
        // scope separately. Contradictory premises cannot prove equality.
        if (rightOccurrence && solver.check() == z3::unsat) {
            solver.pop();
            separateGlobals = true;
            assumeEnclosingFacts(rightSite);
        }
        auto same = ctx.bool_val(true);
        bool complete = true;
        for (size_t i = 0; i < left.size(); ++i) {
            rightOccurrence = false;
            auto a = translate(left[i]);
            rightOccurrence = leftSite != rightSite;
            auto b = translate(right[i]);
            if (a && b) same = same && (*a == *b);
            else complete = false;
        }
        if (solver.check() != z3::sat) return maybeEqual;
        if (check(same) == z3::unsat) return notEqual;
        if (complete && check(!same) == z3::unsat) return definitelyEqual;
        return maybeEqual;
    }
};
}

inline ExpressionEquality BaseDFName::compareIndexedDFs(const IndexedDFName& left,
                                                         const IndexedDFName& right,
                                                         const Vertex* leftSite, const Vertex* rightSite) {
    auto base = dynamic_cast<BaseDFName*>(left._base);
    auto other = dynamic_cast<BaseDFName*>(right._base);
    if (!base || !other) return maybeEqual;
    if (base != other || left._expressionsVector.size() != right._expressionsVector.size()) return notEqual;
    if (left._expressionsVector.empty() || (&left == &right && leftSite == rightSite)) return definitelyEqual;
    return IndexComparison().compare(left._expressionsVector, right._expressionsVector, leftSite, rightSite);
}

inline ExpressionEquality BaseDFName::compareIndexedDFs(const IndexedDFName& left,
                                                         const IndexedDFName& right) {
    // A forwarded access can participate at several vertices. A definite answer
    // for the objects must hold for every pair of their recorded locations.
    auto locations = [](const IndexedDFName& df) {
        std::set<const Vertex*> result;
        for (const auto& site : df.accesses.sites) result.insert(site.vertex);
        if (result.empty()) result.insert(nullptr);
        return result;
    };
    auto rightSites = locations(right);
    std::optional<ExpressionEquality> result;
    for (auto l : locations(left)) {
        for (auto r : rightSites) {
            auto equality = compareIndexedDFs(left, right, l, r);
            if (equality == maybeEqual || (result && *result != equality)) return maybeEqual;
            result = equality;
        }
    }
    return *result;
}
