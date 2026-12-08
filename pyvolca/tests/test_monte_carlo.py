"""Decoding of a Monte Carlo answer, as the engine writes it (wire revision 141)."""

from volca import MonteCarloResult


def _answer(summary, sd, draws):
    return {
        "seed": 7,
        "firstIteration": 100,
        "iterations": 2,
        "basis": {"engine": "0.21.0 (abc)", "databases": [], "methods": {"collection": "c", "modified": False}, "substitutions": [], "parameterSets": []},
        "methods": [{"methodId": "00000000-0000-0000-0000-000000000001", "name": "Climate change", "unit": "kg CO2 eq"}],
        "invalidIterations": [{"iteration": 101, "code": "nearlySingular", "detail": "'db' divided by a pivot of 1e-9"}],
        "cutsAtZero": {"iterationsWithCut": 1, "cuts": 3},
        "processes": [
            {
                "processId": "a_b",
                "activityName": "steel",
                "productName": "steel",
                "deterministic": [2.0],
                "coverage": [{"database": "db", "technosphereDrawn": 1, "technosphereEntries": 4, "biosphereDrawn": 2, "biosphereEntries": 5}],
                "summary": None if not summary else [{"mean": 2.1, "sd": sd, "median": 2.1, "percentile2_5": 2.1, "percentile97_5": 2.1}],
                "draws": draws,
            }
        ],
        "notFound": [],
        "invalid": [],
        "unscorable": [],
        "unsolvable": [],
        "refused": [],
    }


def test_one_valid_iteration_has_no_deviation():
    result = MonteCarloResult.from_json(_answer(summary=True, sd=None, draws=[[2.1]]))
    process = result.processes[0]
    assert result.first_iteration == 100
    assert result.invalid_iterations[0].code == "nearlySingular"
    assert result.cuts_at_zero.cuts == 3
    assert process.coverage[0].technosphere_entries == 4
    assert process.summary is not None and process.summary[0].sd is None
    assert process.draws == [[2.1]]


def test_no_valid_iteration_has_no_summary():
    process = MonteCarloResult.from_json(_answer(summary=False, sd=None, draws=None)).processes[0]
    assert process.summary is None
    assert process.draws is None
