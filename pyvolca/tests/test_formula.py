"""The formula language and the formula check, as pyvolca asks for them."""

import pytest
import requests

from volca import Client, ParameterValue, Scenario, SetParameter, Uncertainty, VolcaError


def test_formula_language_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 72
    session.get.return_value = make_response(
        {
            "functions": [{"name": "sqrt", "form": "function", "usage": "sqrt(x)", "meaning": "the square root of x", "example": "sqrt(16)", "value": 4}],
            "operators": [["a + b", "a - b"], ["-x"]],
            "rules": ["Names are read without case."],
        }
    )
    language = client.formula_language()
    assert session.get.call_args[0][0] == "http://test.local/api/v1/formula-language"
    assert language.functions[0].name == "sqrt" and language.functions[0].value == 4
    assert language.operators == [["a + b", "a - b"], ["-x"]]


def test_check_formula_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 72
    session.post.return_value = make_response({"value": 2.5, "reads": ["yield"], "warnings": [], "problem": None})
    check = client.check_formula("2.5 * yield", process_id="bread", exchange=1)
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/formula-check"
    assert session.post.call_args[1]["json"] == {"formula": "2.5 * yield", "process": "bread", "exchange": 1}
    assert check.value == 2.5 and check.reads == ["yield"] and check.problem is None


def test_check_formula_gives_the_problem_as_an_answer(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 72
    session.post.return_value = make_response({"value": None, "reads": [], "warnings": [], "problem": "no parameter or named line 'nope'"})
    check = client.check_formula("nope")
    assert session.post.call_args[1]["json"] == {"formula": "nope"}
    assert check.value is None and check.problem == "no parameter or named line 'nope'"


def test_formula_routes_need_revision_72(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 71
    with pytest.raises(VolcaError, match="wire revision >= 72"):
        client.check_formula("1")
    with pytest.raises(VolcaError, match="wire revision >= 72"):
        client.formula_language()
    session.post.assert_not_called()
    session.get.assert_not_called()


def test_database_parameters_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 74
    session.get.return_value = make_response(
        [{"name": "distance", "value": 120, "formula": None, "unit": "km", "description": "Truck route", "uncertainty": None}]
    )
    parameters = client.database_parameters()
    assert session.get.call_args[0][0] == "http://test.local/api/v1/db/testdb/parameters"
    assert parameters[0].name == "distance" and parameters[0].value == 120


def test_edit_database_parameters_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 74
    session.post.return_value = make_response(
        {"parametersSet": ["distance"], "parametersRemoved": ["old"], "restatedProcesses": ["a_b"], "transient": False, "warnings": []}
    )
    answer = client.edit_database_parameters(
        set_parameters=[SetParameter("distance", value=150, uncertainty=Uncertainty("uniform", minimum=100, maximum=200))],
        remove_parameters=["old"],
    )
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/parameters"
    assert session.post.call_args[1]["json"] == {
        "setParameters": [{"name": "distance", "value": 150, "uncertainty": {"distribution": "uniform", "minimum": 100, "maximum": 200}}],
        "removeParameters": ["old"],
    }
    assert answer["restatedProcesses"] == ["a_b"]


def test_edit_flows_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 145
    session.post.return_value = make_response({"casSet": ["f1"], "casUnchanged": [], "transient": False, "warnings": []})
    answer = client.edit_flows({"f1": "7446-09-5"}, note="the source says 0")
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/flows"
    assert session.post.call_args[1]["json"] == {"setCas": [{"flow": "f1", "cas": "7446-09-5"}], "note": "the source says 0"}
    assert answer["casSet"] == ["f1"]


def test_edit_flows_needs_revision_145(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 144
    with pytest.raises(VolcaError, match="wire revision >= 145"):
        client.edit_flows({"f1": "7446-09-5"})
    session.post.assert_not_called()


def test_write_recipes_sends_texts_and_what_to_remove(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 169
    session.post.return_value = make_response({"made": [], "files": {"plant.csv": "plant\nnorth\n"}})
    answer = client.write_recipes({"plant.csv": "plant\nnorth\n", "old.toml": None}, note="survey 2026")
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/recipes"
    assert session.post.call_args[1]["json"] == {"files": {"plant.csv": "plant\nnorth\n", "old.toml": None}, "note": "survey 2026"}
    assert answer["files"] == {"plant.csv": "plant\nnorth\n"}


def test_write_recipes_sends_what_a_file_says_to_an_engine_that_reads_it(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    session.post.return_value = make_response({"made": [], "files": {}})
    said = {"plant.csv": {"columns": ["plant"], "rows": [["north"]]}}
    client.write_recipes(said)
    assert session.post.call_args[1]["json"] == {"files": said}
    client._server_wire = 169
    with pytest.raises(VolcaError, match="170"):
        client.write_recipes(said)


def answered(status: int, text: str) -> requests.Response:
    """What the engine answered to a write, as ``requests`` gives it."""
    response = requests.Response()
    response.status_code = status
    response._content = text.encode()
    response.encoding = "utf-8"
    response.request = requests.Request("POST", "http://test.local/api/v1/db/testdb/recipes").prepare()
    return response


def test_a_refusal_names_every_fault():
    faults = "; ".join(f"farm.toml, line {n}: no column and no computed value is named quantty" for n in range(20))
    with pytest.raises(VolcaError) as refused:
        Client._json(answered(400, faults))
    assert str(refused.value).endswith(faults)


def test_an_error_page_is_cut_short():
    with pytest.raises(VolcaError) as refused:
        Client._json(answered(502, "<html>" + "x" * 5000))
    assert len(str(refused.value)) < 400


def test_get_recipes_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 169
    session.get.return_value = make_response({"files": {}, "made": []})
    assert client.get_recipes(db_name="other") == {"files": {}, "made": []}
    assert session.get.call_args[0][0] == "http://test.local/api/v1/db/other/recipes"


def test_get_recipe_lines_names_the_process(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    session.get.return_value = make_response({"recipe": "farm", "variant": "north", "lines": []})
    assert client.get_recipe_lines("a_b")["recipe"] == "farm"
    assert session.get.call_args[0][0] == "http://test.local/api/v1/db/testdb/recipes/lines"
    assert session.get.call_args[1]["params"] == [("process_id", "a_b")]


def test_get_recipe_lines_needs_revision_170(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 169
    with pytest.raises(VolcaError, match="wire revision >= 170"):
        client.get_recipe_lines("a_b")
    session.get.assert_not_called()


def test_compare_variants_sends_the_processes_and_the_unit_when_there_is_one(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 173
    session.post.return_value = make_response({"table": None, "setApart": []})
    assert client.compare_variants(["a_b", "c_d"])["table"] is None
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/variants"
    assert session.post.call_args[1]["json"] == {"processIds": ["a_b", "c_d"]}
    client.compare_variants(["a_b"], unit="kg", db_name="other")
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/other/variants"
    assert session.post.call_args[1]["json"] == {"processIds": ["a_b"], "unit": "kg"}


def test_compare_variants_needs_revision_173(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 172
    with pytest.raises(VolcaError, match="wire revision >= 173"):
        client.compare_variants(["a_b"])
    session.post.assert_not_called()


def test_try_recipes_sends_the_files_and_the_collection(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    session.post.return_value = make_response({"processes": [], "unchanged": 2})
    answer = client.try_recipes({"plant.csv": "plant\nnorth\n", "old.toml": None}, "EF 3.1")
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/recipes/try"
    assert session.post.call_args[1]["json"] == {"files": {"plant.csv": "plant\nnorth\n", "old.toml": None}, "collection": "EF 3.1"}
    assert answer["unchanged"] == 2


def test_the_processes_that_change_sides_are_sent_when_there_are_some(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    session.post.return_value = make_response({"takenOver": [], "kept": []})
    client.write_recipes({}, take_over=["a_b"], keep=["c_d"])
    assert session.post.call_args[1]["json"] == {"files": {}, "takeOver": ["a_b"], "keep": ["c_d"]}
    client.try_recipes({}, "EF 3.1", keep=["c_d"])
    assert session.post.call_args[1]["json"] == {"files": {}, "collection": "EF 3.1", "keep": ["c_d"]}


def test_taking_over_needs_revision_170(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 169
    with pytest.raises(VolcaError, match="wire revision >= 170"):
        client.write_recipes({}, take_over=["a_b"])
    session.post.assert_not_called()


def test_try_recipes_needs_revision_170(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 169
    with pytest.raises(VolcaError, match="wire revision >= 170"):
        client.try_recipes({}, "EF 3.1")
    session.post.assert_not_called()


def test_recipes_need_revision_169(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 168
    with pytest.raises(VolcaError, match="wire revision >= 169"):
        client.write_recipes({"plant.csv": "plant\nnorth\n"})
    with pytest.raises(VolcaError, match="wire revision >= 169"):
        client.get_recipes()
    session.post.assert_not_called()


def test_edit_flows_subcompartment_dispatch_and_revision(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 146
    with pytest.raises(VolcaError, match="wire revision >= 147"):
        client.edit_flows(set_subcompartment={"f1": "in ground"})
    session.post.assert_not_called()
    client._server_wire = 147
    session.post.return_value = make_response({"casSet": [], "casUnchanged": [], "subcompartmentSet": ["f1"], "subcompartmentUnchanged": [], "transient": False, "warnings": []})
    answer = client.edit_flows(set_subcompartment={"f1": "in ground"})
    assert session.post.call_args[1]["json"] == {"setSubcompartment": [{"flow": "f1", "subcompartment": "in ground"}]}
    assert answer["subcompartmentSet"] == ["f1"]


def test_database_parameters_need_revision_74(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 73
    with pytest.raises(VolcaError, match="wire revision >= 74"):
        client.database_parameters()
    with pytest.raises(VolcaError, match="wire revision >= 74"):
        client.edit_database_parameters(remove_parameters=["old"])
    session.post.assert_not_called()
    session.get.assert_not_called()


def test_scenarios_dispatch(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 75
    saved = [{"name": "high salt", "parameters": [{"process": None, "name": "salt_kg", "value": 0.02}], "problem": None}]
    session.get.return_value = make_response(saved)
    assert client.scenarios() == [Scenario("high salt", [ParameterValue("salt_kg", 0.02)])]
    assert session.get.call_args[0][0] == "http://test.local/api/v1/db/testdb/scenarios"

    session.put.return_value = make_response(saved)
    client.save_scenario("high salt", [ParameterValue("salt_kg", 0.02)])
    assert session.put.call_args[0][0] == "http://test.local/api/v1/db/testdb/scenarios/high%20salt"
    assert session.put.call_args[1]["json"] == {"parameters": [{"name": "salt_kg", "value": 0.02}]}

    session.delete.return_value = make_response([])
    assert client.drop_scenario("high salt") == []
    assert session.delete.call_args[0][0] == "http://test.local/api/v1/db/testdb/scenarios/high%20salt"


def test_scenario_shipped_with_the_database():
    shipped = {"name": "Widgets: High", "parameters": [{"process": None, "name": "a", "value": 5}], "problem": None, "shipped": True}
    assert Scenario.from_json(shipped).shipped
    assert not Scenario.from_json({"name": "high salt", "parameters": []}).shipped


def test_scenarios_need_revision_75(mocked_client):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 74
    with pytest.raises(VolcaError, match="wire revision >= 75"):
        client.scenarios()
    with pytest.raises(VolcaError, match="wire revision >= 75"):
        client.save_scenario("x", [ParameterValue("salt_kg", 1)])
    session.get.assert_not_called()
    session.put.assert_not_called()


def test_propose_recipes_names_the_processes_and_their_database(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    answer = {"files": {}, "takeOver": ["a_b"], "unstated": {}}
    session.post.return_value = make_response(answer)
    assert client.propose_recipes(["a_b"]) == answer
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/recipes/from"
    assert session.post.call_args[1]["json"] == {"processIds": ["a_b"]}
    client.propose_recipes(["a_b"], other_database="other")
    assert session.post.call_args[1]["json"] == {"processIds": ["a_b"], "otherDatabase": "other"}
    client._server_wire = 169
    with pytest.raises(VolcaError, match="wire revision >= 170"):
        client.propose_recipes(["a_b"])


def test_get_recipe_sheet_sends_nothing_for_the_model_as_it_is(mocked_client, make_response):
    client, session = mocked_client
    client._checked = True
    client._server_wire = 170
    session.post.return_value = make_response({"says": {}, "variants": [], "choices": [], "refusals": []})
    assert client.get_recipe_sheet(recipe="bakery")["variants"] == []
    assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/recipes/sheet"
    assert session.post.call_args[1]["json"] == {"files": {}, "recipe": "bakery"}
    client._server_wire = 169
    with pytest.raises(VolcaError, match="wire revision >= 170"):
        client.get_recipe_sheet()
