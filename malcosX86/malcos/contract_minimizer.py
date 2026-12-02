import os, shutil, glob, json
from collections import defaultdict
from .factory import Factory
from .config import MALCOS_CONF
from .analyser import is_ignored_measurement
import numpy as np
from datetime import datetime

class ContractMinimizer():
    """
    Main class for the contract minimizer module.
    It reruns the programs and inputs of the rounds where violations were found and selects, among
    the clauses of the candidate contract, the subset that keeps every pair of inputs the target
    distinguishes (and the full candidate distinguishes too), i.e., soundness 1.0 on these rounds,
    with the fewest over-leaked pairs (pairs the target does not distinguish), and then with the
    fewest clauses.

    The contract traces keep a None for every clause and instruction where nothing is observed, so a
    set of clauses distinguishes a pair of inputs iff one of its clauses does: the pairs a selection
    distinguishes are the union of the pairs of its clauses (red-blue set cover, solved exactly as an
    integer linear program). Pairs distinguished by the same clauses are merged into weighted groups.
    """

    # Weights of the uncovered target pairs for the trade-off curve between soundness and
    # over-leaking (curve.json). Only reported: the selection always covers every target pair
    CURVE_WEIGHTS = (0.1, 1, 10)

    # Time limits of the solver (seconds): for the selection (each of its two steps) and for each
    # point of the curve. When a limit is hit, the best solution found is used, and the greedy
    # selection is kept if it is better
    SOLVER_TIME_LIMIT = 300
    CURVE_TIME_LIMIT = 60

    def __init__(self, synthesizer, dest, cex_dir, instruction_set, timestamp):
        self.synthesizer = synthesizer
        self.contract_cand = MALCOS_CONF.contract_cand
        self.final_directory = dest
        self.cex_directory = cex_dir
        self.instruction_set = instruction_set
        self.timestamp = timestamp
        # All the candidate clauses, the least over-leaking first (final-sorted-contract.out)
        self.ranked_clauses = []

    def move_counterexamples(self):
        """
        Move each counterexample to final_directory/violation-<timestamp>/:
        - program.asm: the program where the violation was found
        - input_<id>.bin: all the inputs of that round (including the boosted ones)
        - cex.json: which two of them are the counterexample pair
        """
        final_dir = self.final_directory
        if not os.path.isdir(self.cex_directory):
            return  # no violation found yet

        for sub_dir in next(os.walk(self.cex_directory))[1]:
            src_path = os.path.join(self.cex_directory, sub_dir)
            dest_path = os.path.join(final_dir, sub_dir)
            if os.path.exists(os.path.join(dest_path, "program.asm")):
                continue  # already moved (this is called again on every reset)
            os.makedirs(dest_path, exist_ok=True)

            # Only the top level: minimized/ holds the minimization outputs, not the round
            files = glob.glob(f"{src_path}/input_*.bin") + \
                [os.path.join(src_path, name) for name in ("program.asm", "program.o", "cex.json")]
            for file in files:
                if os.path.exists(file):
                    shutil.move(file, dest_path)

            n_inputs = len(glob.glob(f"{dest_path}/input_*.bin"))
            print(f"[INFO] Moved {sub_dir} to {final_dir}: program + {n_inputs} inputs")

    # ==============================================================================================
    # Pairs of inputs

    def collect_pairs(self, working_directory, instruction_set):
        """
        Rerun every saved round (program + all its inputs, no boosting) and group its pairs of
        inputs by signature: the set of clauses that distinguish the pair (packed bits).
        :return: (target groups, other groups, target pairs that no clause distinguishes,
                  per-clause target pairs, per-clause over-leaked pairs, traced rounds); the groups
                  map signature -> number of pairs
        """
        # Adjusting some parameters for contract minimization
        MALCOS_CONF.program_generator_seed = self.synthesizer.init_prog_gen_seed
        self.synthesizer.reset_cand = False
        self.synthesizer.num_test_cases = 1

        n_clauses = len(self.contract_cand)
        target_groups, other_groups = defaultdict(int), defaultdict(int)
        uncoverable = 0
        clause_target = np.zeros(n_clauses, dtype=np.int64)
        clause_overleak = np.zeros(n_clauses, dtype=np.int64)
        n_rounds = 0

        directories = sorted(d for d in os.listdir(working_directory)
                             if os.path.isdir(os.path.join(working_directory, d)))
        for i, dirs in enumerate(directories, start=1):
            tcdir = os.path.join(working_directory, dirs)
            input_files = sorted(glob.glob(f"{tcdir}/input_*.bin"))
            if not os.path.exists(f"{tcdir}/program.asm") or len(input_files) < 2:
                print(f"[minimizer] Skipping {tcdir}: no program or inputs")
                continue
            print(f"[minimizer] Running test case: {tcdir} [{i}/{len(directories)}]")

            # The saved inputs are traced as they are (no boosting)
            fuzzer_minimizer = Factory.get_fuzzer(instruction_set, working_directory,
                                                  tcdir + '/program.asm', input_files)
            self.synthesizer.metric = 'precision'
            self.synthesizer.ctraces = self.synthesizer.htraces = None
            self.synthesizer.start_synth(fuzzer_minimizer, True, False)
            ctraces, htraces = self.synthesizer.ctraces, self.synthesizer.htraces
            if not ctraces or not htraces:
                print(f"[minimizer] {tcdir} could not be traced: skipped")
                continue
            n_rounds += 1

            # Target classes, with the analyser (as the fuzzer does), so that this also works when
            # the htraces come from a CPU; ignored or corrupted measurements are left out
            classes = np.full(len(htraces), -1)
            representatives = []
            for idx, htrace in enumerate(htraces):
                if is_ignored_measurement(htrace):
                    continue
                for cls, rep in enumerate(representatives):
                    if fuzzer_minimizer.analyser.htraces_are_equivalent(htraces[rep], htrace):
                        classes[idx] = cls
                        break
                else:
                    representatives.append(idx)
                    classes[idx] = len(representatives) - 1

            a, b = np.triu_indices(len(ctraces), 1)
            valid = (classes[a] >= 0) & (classes[b] >= 0)
            a, b = a[valid], b[valid]
            target = classes[a] != classes[b]

            # distinguished[k, p]: clause k distinguishes pair p
            distinguished = np.empty((n_clauses, len(a)), dtype=bool)
            for k in range(n_clauses):
                hashes = np.array([ctrace._etraces[k]._hash for ctrace in ctraces], dtype=np.uint64)
                distinguished[k] = hashes[a] != hashes[b]
            clause_target += (distinguished & target).sum(axis=1)
            clause_overleak += (distinguished & ~target).sum(axis=1)

            signatures = np.packbits(distinguished, axis=0).T  # one row per pair
            for mask, groups in ((target, target_groups), (~target, other_groups)):
                if not mask.any():
                    continue
                unique, counts = np.unique(signatures[mask], axis=0, return_counts=True)
                for signature, count in zip(unique, counts):
                    if not signature.any():
                        if groups is target_groups:
                            uncoverable += int(count)
                        continue  # pairs no clause distinguishes: nothing to cover or to avoid
                    groups[signature.tobytes()] += int(count)
            print(f"[minimizer] {int(target.sum())} target pairs and {int((~target).sum())} other pairs "
                  f"among {len(ctraces)} inputs")

        return target_groups, other_groups, uncoverable, clause_target, clause_overleak, n_rounds

    # ==============================================================================================
    # Selection

    def _members(self, groups):
        """ Signatures -> (clause indices of each group, weights) """
        n_clauses = len(self.contract_cand)
        members = [np.flatnonzero(np.unpackbits(np.frombuffer(sig, dtype=np.uint8))[:n_clauses])
                   for sig in groups]
        return members, np.array(list(groups.values()), dtype=float)

    def _solve(self, blue, blue_w, red, red_w, weight=None, max_red=None, minimize_clauses=False,
               time_limit=None):
        """
        Integer linear program over x_c (clause selected), y_g (other group g distinguished, i.e.,
        over-leaked) and u_g (target group g left uncovered):
            target group g:  sum_{c in g} x_c + u_g >= 1
            other group g:   y_g >= x_c                 for every c in g
        - weight None: every target group covered (u = 0); otherwise u_g costs weight per pair
        - minimize the over-leaked pairs (+ weight * uncovered target pairs), or, with
          minimize_clauses, the number of clauses with at most max_red over-leaked pairs
        :return: (selected clause indices, optimal) or (None, False) if no solution was found
        """
        from scipy.optimize import LinearConstraint, Bounds, milp
        from scipy.sparse import coo_matrix

        nx, ny, nu = len(self.contract_cand), len(red), len(blue)
        n = nx + ny + nu
        rows, cols, vals, lower, upper = [], [], [], [], []
        r = 0
        for g, members in enumerate(blue):
            rows += [r] * (len(members) + 1)
            cols += list(members) + [nx + ny + g]
            vals += [1.0] * (len(members) + 1)
            lower.append(1.0); upper.append(np.inf)
            r += 1
        for g, members in enumerate(red):
            for c in members:
                rows += [r, r]
                cols += [nx + g, int(c)]
                vals += [1.0, -1.0]
                lower.append(0.0); upper.append(np.inf)
                r += 1
        if max_red is not None:
            rows += [r] * ny
            cols += list(range(nx, nx + ny))
            vals += list(red_w)
            lower.append(-np.inf); upper.append(max_red)
            r += 1
        constraints = LinearConstraint(coo_matrix((vals, (rows, cols)), shape=(r, n)).tocsr(), lower, upper)

        if minimize_clauses:
            cost = np.concatenate([np.ones(nx), np.zeros(ny + nu)])
        else:
            # A clause costs less than any pair (all of them together cost < 1), so that no clause
            # adding nothing is selected, without changing the fewest over-leaked pairs found. Also
            # when weight is None: if the second step (fewest clauses) finds no solution in time,
            # its selection is kept as it is
            clause_cost = 1.0 / (nx + 1)
            cost = np.concatenate([np.full(nx, clause_cost), red_w,
                                   np.zeros(nu) if weight is None else weight * blue_w])
        var_upper = np.ones(n)
        if weight is None:
            var_upper[nx + ny:] = 0.0
        res = milp(cost, constraints=constraints, integrality=np.ones(n),
                   bounds=Bounds(np.zeros(n), var_upper),
                   options={'time_limit': time_limit or self.SOLVER_TIME_LIMIT, 'mip_rel_gap': 0, 'disp': False})
        if res.x is None:
            return None, False
        return [int(k) for k in np.flatnonzero(res.x[:nx] > 0.5)], res.status == 0

    def _greedy(self, blue, blue_w, red, red_w):
        """ Fallback: add the clause with the most new target pairs per new over-leaked pair until
        every target group is covered, then drop the clauses that add nothing """
        n_clauses = len(self.contract_cand)
        in_blue = np.zeros((n_clauses, len(blue)), dtype=bool)
        in_red = np.zeros((n_clauses, len(red)), dtype=bool)
        for g, members in enumerate(blue):
            in_blue[members, g] = True
        for g, members in enumerate(red):
            in_red[members, g] = True

        selected = []
        covered = np.zeros(len(blue), dtype=bool)
        leaked = np.zeros(len(red), dtype=bool)
        while not covered.all():
            new_blue = (in_blue & ~covered) @ blue_w
            new_red = (in_red & ~leaked) @ red_w
            ratio = np.where(new_blue > 0, new_blue / (new_red + 1), -1)
            k = int(np.argmax(ratio))
            if ratio[k] <= 0:
                break
            selected.append(k)
            covered |= in_blue[k]
            leaked |= in_red[k]
        for k in reversed(list(selected)):
            rest = [j for j in selected if j != k]
            if rest and in_blue[rest].any(axis=0).all() and \
                    in_red[rest].any(axis=0) @ red_w <= in_red[selected].any(axis=0) @ red_w:
                selected = rest
        return selected

    def _evaluate(self, selected, blue, blue_w, red, red_w):
        """ (target pairs kept, over-leaked pairs) of a selection """
        chosen = set(selected)
        kept = sum(w for members, w in zip(blue, blue_w) if chosen.intersection(members.tolist()))
        leaked = sum(w for members, w in zip(red, red_w) if chosen.intersection(members.tolist()))
        return int(kept), int(leaked)

    def minimize(self, working_directory, instruction_set):
        """ Select the clauses (see the class description) and save data.json and curve.json in
        working_directory. Returns the selected clauses """
        print(f"[INFO] Minimizing the contract: {len(self.contract_cand)} candidate clauses")
        target_groups, other_groups, uncoverable, clause_target, clause_overleak, n_rounds = \
            self.collect_pairs(working_directory, instruction_set)

        # All the clauses, the least over-leaking first (more target pairs first on ties)
        order = sorted(range(len(self.contract_cand)), key=lambda k: (clause_overleak[k], -clause_target[k]))
        self.ranked_clauses = [self.contract_cand[k] for k in order]

        if not target_groups:
            print(f"[WARN] No target pair is distinguished by any clause ({n_rounds} rounds traced). "
                  f"Keeping the contract unchanged.")
            return MALCOS_CONF.contract_cand

        blue, blue_w = self._members(target_groups)
        red, red_w = self._members(other_groups)
        total_blue = int(blue_w.sum())
        total_red = int(red_w.sum()) if len(red_w) else 0
        print(f"[minimizer] {n_rounds} rounds: {total_blue} target pairs to keep ({len(blue)} groups), "
              f"{uncoverable} target pairs no clause distinguishes, {total_red} over-leakable pairs "
              f"({len(red)} groups)")

        # Greedy selection first (fast); then the solver: 1. the fewest over-leaked pairs covering
        # every target pair, 2. the fewest clauses with them. The best of both is kept
        greedy = self._greedy(blue, blue_w, red, red_w)
        candidates = [('greedy', greedy, False)]
        solver_available = True
        try:
            selected, optimal = self._solve(blue, blue_w, red, red_w)
            if selected is not None:
                _, min_red = self._evaluate(selected, blue, blue_w, red, red_w)
                fewer, optimal_clauses = self._solve(blue, blue_w, red, red_w, max_red=min_red,
                                                     minimize_clauses=True)
                if fewer is not None:
                    selected, optimal = fewer, optimal and optimal_clauses
                # first: on a tie the solver's selection is kept (it may be proven optimal)
                candidates.insert(0, ('ilp', selected, optimal))
        except ImportError:
            solver_available = False
            print("[WARN] The solver (scipy.optimize.milp) is not available: using the greedy selection")

        def quality(candidate):
            # every target pair kept first, then the fewest over-leaked pairs, then the fewest clauses
            kept_, leaked_ = self._evaluate(candidate[1], blue, blue_w, red, red_w)
            return (-kept_, leaked_, len(candidate[1]))
        method, selected, optimal = min(candidates, key=quality)
        kept, leaked = self._evaluate(selected, blue, blue_w, red, red_w)
        for name, other, _ in candidates:
            other_kept, other_leaked = self._evaluate(other, blue, blue_w, red, red_w)
            print(f"[minimizer] {name}: {len(other)} clauses, {other_kept}/{total_blue} target pairs kept, "
                  f"{other_leaked}/{total_red} pairs over-leaked")
        print(f"[minimizer] Selected {len(selected)} clauses ({method}{', optimal' if optimal else ', NOT proven optimal'}): "
              f"{kept}/{total_blue} target pairs kept, {leaked}/{total_red} pairs over-leaked")

        # Trade-off curve (only reported)
        curve = []
        if solver_available:
            for weight in self.CURVE_WEIGHTS:
                point, point_optimal = self._solve(blue, blue_w, red, red_w, weight=weight,
                                                   time_limit=self.CURVE_TIME_LIMIT)
                if point is None:
                    continue
                point_kept, point_leaked = self._evaluate(point, blue, blue_w, red, red_w)
                curve.append({'weight': weight, 'optimal': bool(point_optimal), 'n_clauses': len(point),
                              'target_pairs_kept': point_kept, 'over_leaked_pairs': point_leaked,
                              'clauses': [self.contract_cand[k] for k in point]})
                print(f"[minimizer] curve weight {weight}: {len(point)} clauses, "
                      f"{100 * point_kept / total_blue:.1f}% target pairs kept, {point_leaked} pairs over-leaked"
                      f"{'' if point_optimal else ' (time limit: not optimal)'}")
        with open(f"{working_directory}/curve.json", "w") as f:
            json.dump({'target_pairs': total_blue, 'over_leakable_pairs': total_red,
                       'selected': {'method': method, 'optimal': bool(optimal), 'n_clauses': len(selected),
                                    'target_pairs_kept': kept, 'over_leaked_pairs': leaked},
                       'curve': curve}, f, indent=4)

        data = [{'cl': self.contract_cand[k], 'selected': k in selected,
                 'target_pairs': int(clause_target[k]), 'over_leaked_pairs': int(clause_overleak[k])}
                for k in order]
        with open(f"{working_directory}/data.json", "w") as f:
            json.dump(data, f, indent=4)

        # The clauses keeping the most target pairs first
        return [self.contract_cand[k] for k in sorted(selected, key=lambda k: -clause_target[k])]
