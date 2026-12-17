"""Reading the engine's answer to why two processes' scores differ, and asking it.

Pure parsing and dispatch: the answer is shaped as wire revision 151 writes it
(a bakery's bread against another's, for climate change), so no engine binary
is needed.
"""

from __future__ import annotations

import copy

import pytest

from volca import Compartment, FlowLine, ScoreDifference, SideLine, SupplierLine, VolcaError

_METHOD_ID = "00000007-0000-0000-0000-000000000001"
_BREAD = "00000001-0000-0000-0000-000000000001_00000001-0000-0000-0000-000000000002"
_FLOUR = "00000002-0000-0000-0000-000000000001_00000002-0000-0000-0000-000000000002"


def _sides(base, other) -> dict:
    return {"base": base, "other": other}


def _part(line: dict, kind: str, contributions: dict, **fields) -> dict:
    return {
        "line": line,
        "kind": kind,
        "contributions": contributions,
        "amounts": _sides(None, None),
        "amountPart": None,
        "supplierPart": None,
        "reason": None,
        "open": None,
        "database": None,
        **fields,
    }


def _tech(name: str) -> dict:
    return {"tag": "OnFlow", "flowName": name, "compartment": None, "role": {"tag": "TechLine", "role": "Input"}}


ANSWER = {
    "method": {"id": _METHOD_ID, "name": "Climate change", "unit": "kg CO2 eq"},
    "collection": "model",
    "base": {"database": "bakery", "processId": _BREAD, "name": "bread", "unit": "kg", "score": 2.5},
    "other": {"database": "bakery2", "processId": _BREAD, "name": "bread", "unit": "kg", "score": 7.9},
    "scale": 1.0,
    "gap": 5.4,
    "sum": 5.4,
    "rest": 0.0,
    "parts": [
        _part(
            _tech("electricity"),
            "unsplit",
            _sides(1.0, 5.0),
            amounts=_sides({"amount": 1.0, "unit": "kg"}, {"amount": 1.4, "unit": "kg"}),
            reason="A side draws the line on more than one supplier.",
        ),
        _part(
            {"tag": "OnFlow", "flowName": "carbon dioxide", "compartment": {"name": "air", "sub": None}, "role": {"tag": "BioLine", "direction": "Emission"}},
            "split",
            _sides(1.0, 1.5),
            amounts=_sides({"amount": 1.0, "unit": "kg"}, {"amount": 1.5, "unit": "kg"}),
            amountPart=0.5,
            supplierPart=0.0,
        ),
        _part(
            _tech("flour"),
            "split",
            _sides(0.5, 0.9),
            amounts=_sides({"amount": 2.0, "unit": "kg"}, {"amount": 3.0, "unit": "kg"}),
            amountPart=0.275,
            supplierPart=0.125,
            open={
                "base": {"database": "bakery", "processId": _FLOUR},
                "other": {"database": "bakery2", "processId": _FLOUR},
                "factor": 2.5,
            },
        ),
    ],
    # Two more parts were left out by the limit: a supplier added (+0.6) and one removed (-0.1).
    "others": {"count": 2, "contribution": 0.5},
}


def test_every_field_of_an_answer_is_read():
    d = ScoreDifference.from_json(ANSWER)
    assert (d.method.method_id, d.method.name, d.method.unit) == (_METHOD_ID, "Climate change", "kg CO2 eq")
    assert d.collection == "model"
    assert (d.base.database, d.base.process_id, d.base.name, d.base.unit, d.base.score) == ("bakery", _BREAD, "bread", "kg", 2.5)
    assert (d.other.database, d.other.score) == ("bakery2", 7.9)
    assert (d.scale, d.gap, d.sum, d.rest) == (1.0, 5.4, 5.4, 0.0)

    unsplit, co2, flour = d.parts
    assert unsplit.kind == "unsplit" and unsplit.reason.startswith("A side draws") and unsplit.amount_part is None and unsplit.open is None
    assert unsplit.line == FlowLine("electricity", None, "technosphere", "Input")
    assert [(a.amount, a.unit) for a in unsplit.amounts] == [(1.0, "kg"), (1.4, "kg")]
    assert co2.line == FlowLine("carbon dioxide", Compartment("air", None), "biosphere", "Emission")
    assert co2.amounts[1].amount == 1.5 and co2.amounts[1].unit == "kg"
    assert (co2.amount_part, co2.supplier_part, co2.open) == (0.5, 0.0, None)
    assert (flour.amount_part, flour.supplier_part) == (0.275, 0.125)
    assert flour.open.base == ("bakery", _FLOUR) and flour.open.other == ("bakery2", _FLOUR)
    assert flour.open.factor == 2.5
    assert (d.others.count, d.others.contribution) == (2, 0.5)


def test_the_parts_and_the_others_add_up_to_the_sum():
    d = ScoreDifference.from_json(ANSWER)
    assert [p.delta for p in d.parts] == pytest.approx([4.0, 0.5, 0.4])
    assert sum(p.delta for p in d.parts) + d.others.contribution == pytest.approx(d.sum)
    assert d.sum + d.rest == pytest.approx(d.gap)


def test_an_opening_is_asked_back_as_it_is_read():
    flour = ScoreDifference.from_json(ANSWER).parts[2]
    assert flour.open.pair == (("bakery", _FLOUR), ("bakery2", _FLOUR))


def test_the_other_kinds_of_part_and_line_are_read():
    answer = copy.deepcopy(ANSWER)
    answer["others"] = None
    answer["parts"] = [
        _part({"tag": "OnSupplier", "supplier": "electricity"}, "added", _sides(0.0, 0.5), amounts=_sides(None, {"amount": 0.5, "unit": "kg"})),
        _part(_tech("sugar"), "removed", _sides(0.1, 0.0), amounts=_sides({"amount": 0.2, "unit": "kg"}, None)),
        _part({"tag": "OnSide", "database": "dep"}, "withheld", _sides(0.3, 0.0), database="dep"),
    ]
    d = ScoreDifference.from_json(answer)
    added, removed, withheld = d.parts
    assert added.line == SupplierLine("electricity") and added.amounts[0] is None and added.delta == pytest.approx(0.5)
    assert removed.kind == "removed" and removed.amounts[1] is None and removed.delta == pytest.approx(-0.1)
    assert withheld.line == SideLine("dep") and withheld.kind == "withheld" and withheld.database == "dep"
    assert d.others is None


def test_an_unknown_line_tag_is_refused():
    odd = {**ANSWER, "parts": [_part({"tag": "OnWhatever", "database": "x"}, "split", _sides(1.0, 2.0))]}
    with pytest.raises(ValueError, match="unknown line tag 'OnWhatever'"):
        ScoreDifference.from_json(odd)


def test_an_unknown_part_kind_is_refused():
    odd = {**ANSWER, "parts": [_part(_tech("flour"), "reshuffled", _sides(1.0, 2.0))]}
    with pytest.raises(ValueError, match="unknown part kind 'reshuffled'"):
        ScoreDifference.from_json(odd)


def _asked(mocked_client, make_response, wire: int):
    client, session = mocked_client
    client._checked = True
    client._server_wire = wire
    session.get.return_value = make_response(ANSWER)
    return client, session


def test_the_two_processes_the_method_and_the_pair_to_open_are_sent(mocked_client, make_response):
    client, session = _asked(mocked_client, make_response, 151)
    d = client.explain_score_difference(
        "proc_a",
        "proc_b",
        method=_METHOD_ID,
        other_database="other",
        collection="model",
        limit=5,
        exclude_long_term=True,
        open=(("bakery", _FLOUR), ("bakery2", _FLOUR)),
    )
    assert session.get.call_args[0][0] == "http://test.local/api/v1/db/testdb/activity/proc_a/score-difference"
    assert dict(session.get.call_args[1]["params"]) == {
        "other_process_id": "proc_b",
        "method": _METHOD_ID,
        "other_database": "other",
        "collection": "model",
        "limit": "5",
        "exclude-long-term": "true",
        "open_database": "bakery",
        "open_process_id": _FLOUR,
        "other_open_database": "bakery2",
        "other_open_process_id": _FLOUR,
    }
    assert isinstance(d, ScoreDifference) and d.gap == 5.4


def test_what_is_not_asked_is_not_sent(mocked_client, make_response):
    client, session = _asked(mocked_client, make_response, 151)
    client.explain_score_difference("proc_a", "proc_b", method=_METHOD_ID)
    assert dict(session.get.call_args[1]["params"]) == {"other_process_id": "proc_b", "method": _METHOD_ID}


def test_an_engine_before_the_route_is_refused(mocked_client, make_response):
    client, session = _asked(mocked_client, make_response, 150)
    with pytest.raises(VolcaError, match="explain_score_difference needs engine wire revision >= 151"):
        client.explain_score_difference("proc_a", "proc_b", method=_METHOD_ID)
    session.get.assert_not_called()
