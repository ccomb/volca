"""Offline request-shaping tests for the database write operations.

These endpoints (copy / delete / relink / export / add-/remove-dependency)
carry no operationId: they bypass the OpenAPI dispatcher and build their
URLs directly. They also do not exist in any released engine binary, so these
tests never touch a live engine: they mock ``Client._session`` and assert on
the wire shape (URL, JSON body, raw-bytes handling, format validation, error
surfacing).
"""

from __future__ import annotations

import urllib.parse
from datetime import date

import pytest

from volca.client import Client, VolcaError
from volca.types import (
    Activity,
    ActivityDetail,
    ActivityEdit,
    ActivityInput,
    BioDirection,
    BioExchange,
    ExchangeSelector,
    Price,
    Product,
    SetAmount,
    SetComment,
    SetFormula,
    SetParameter,
    SetDryMass,
    SetWetMass,
    SetPrice,
    TechInput,
    Uncertainty,
    RecipeVariant,
    WholeProcess,
)

# The tests that name a wire speak to an engine at the wire their feature needs,
# which is below the floor pyvolca requires of an engine as a whole.
pytestmark = pytest.mark.usefixtures("feature_gates_only")


def _ok(session, json_body: dict) -> None:
    """Wire the mocked session's POST to return a 200 with ``json_body``."""
    from tests.conftest import _make_response

    session.post.return_value = _make_response(json_body)


# ---------------------------------------------------------------------------
# delete
# ---------------------------------------------------------------------------


class TestDelete:
    def test_body_shape_with_dict_classifications(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 3, "spared": 1})
        result = client.delete_activities(
            name="wheat",
            location="FR",
            classifications=[{"system": "ISIC", "value": "01", "mode": "exact"}],
            exact=True,
            keep=["a_b"],
            extra=["c_d"],
            spare=True,
        )
        assert (result["deleted"], result["spared"]) == (3, 1)
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/testdb/delete"
        body = session.post.call_args[1]["json"]
        # Blank filters are omitted entirely: product was not supplied, so its
        # key is absent rather than sent as "".
        assert body == {
            "name": "wheat",
            "location": "FR",
            "classifications": [{"system": "ISIC", "value": "01", "mode": "exact"}],
            "exact": True,
            "keep": ["a_b"],
            "extra": ["c_d"],
            "spare": True,
        }

    def test_classification_entries_are_sent_as_a_mode(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 0, "spared": 0})
        client.delete_activities(
            classifications=[
                ("CPC", "012"),
                ("ISIC", "01", True),
                ("ISIC", "02", "not-contains"),
                {"system": "NAICS", "value": "11", "exact": True},
                {"system": "NAICS", "value": "12", "mode": "not-exact"},
            ],
            spare=False,
        )
        body = session.post.call_args[1]["json"]
        assert body["classifications"] == [
            {"system": "CPC", "value": "012", "mode": "contains"},
            {"system": "ISIC", "value": "01", "mode": "exact"},
            {"system": "ISIC", "value": "02", "mode": "not-contains"},
            {"system": "NAICS", "value": "11", "mode": "exact"},
            {"system": "NAICS", "value": "12", "mode": "not-exact"},
        ]

    def test_spare_is_always_chosen_by_the_caller(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(TypeError, match="spare"):
            client.delete_activities(product="x")  # type: ignore[call-arg]
        session.post.assert_not_called()

    def test_spare_false_is_sent_not_left_out(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 0, "spared": 0})
        client.delete_activities(product="x", spare=False)
        body = session.post.call_args[1]["json"]
        assert body["spare"] is False
        assert body["classifications"] == []
        assert body["keep"] == []
        assert body["extra"] == []
        assert body["exact"] is False
        # An unsupplied name is omitted, never sent as "": a regression to the
        # always-send-empty-string body would make the engine read "name":""
        # as a real (unsatisfiable) filter and silently delete nothing.
        assert "name" not in body
        assert "excludeName" not in body and "dryRun" not in body

    def test_exclusions_and_dry_run_are_sent(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 2, "spared": 1})
        client.delete_activities(
            exclude_name=["CIQUAL"],
            exclude_location=["FR", "DE"],
            spare=True,
            dry_run=True,
        )
        body = session.post.call_args[1]["json"]
        assert body["excludeName"] == ["CIQUAL"]
        assert body["excludeLocation"] == ["FR", "DE"]
        assert body["dryRun"] is True

    def test_a_bare_string_is_one_exclusion(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 2, "spared": 0})
        client.delete_activities(exclude_name="bread", exclude_location="FR", spare=False)
        body = session.post.call_args[1]["json"]
        assert body["excludeName"] == ["bread"]
        assert body["excludeLocation"] == ["FR"]

    def test_blank_filters_are_omitted(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 0, "spared": 0})
        client.delete_activities(product="milk", spare=True)
        body = session.post.call_args[1]["json"]
        assert "name" not in body
        assert "location" not in body
        assert body["product"] == "milk"

    def test_malformed_classification_dict_raises(self, mocked_client):
        client, _ = mocked_client
        with pytest.raises(VolcaError, match="missing keys"):
            client.delete_activities(classifications=[{"system": "ISIC"}], spare=True)

    def test_both_exact_and_mode_in_one_entry_raises(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="mode or exact"):
            client.delete_activities(
                classifications=[{"system": "ISIC", "value": "01", "exact": True, "mode": "exact"}],
                spare=True,
            )
        session.post.assert_not_called()

    def test_in_band_failure_raises(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": False, "message": "nothing matched"})
        with pytest.raises(VolcaError, match="nothing matched"):
            client.delete_activities(name="x", spare=True)

    def test_refuses_an_engine_below_114(self, mocked_client):
        # An older engine would not read spare: it drops the unknown key, and a
        # delete that was meant to spare would cut, so nothing is sent.
        client, session = mocked_client
        _version_ok(session, wire=113)
        with pytest.raises(VolcaError, match="wire revision >= 114"):
            client.delete_activities(name="x", spare=True)
        session.post.assert_not_called()


def _version_ok(session, wire: int) -> None:
    """Wire the mocked session's GET (used by get_version) to a wire response."""
    from tests.conftest import _make_response

    session.get.return_value = _make_response(
        {
            "version": "0.9.3",
            "gitHash": "abc1234",
            "gitTag": "v0.9.3",
            "buildTarget": "x86_64-linux",
            "wireVersion": wire,
        }
    )


class TestDeleteByIds:
    def test_ids_body_shape_behind_the_wire_gate(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=114)
        _ok(session, {"success": True, "message": "ok", "deleted": 2, "spared": 0})
        result = client.delete_activities(ids=["a_b", "c_d"], keep=["a_b"], spare=False)
        assert result["deleted"] == 2
        body = session.post.call_args[1]["json"]
        assert body["ids"] == ["a_b", "c_d"]
        assert body["keep"] == ["a_b"]
        # ids names the selection verbatim: no filter keys ride along.
        assert "name" not in body and "product" not in body

    def test_ids_refused_with_filter_arguments(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="cannot be combined"):
            client.delete_activities(ids=["a_b"], name="wheat", spare=True)
        with pytest.raises(VolcaError, match="cannot be combined"):
            client.delete_activities(ids=["a_b"], exact=True, spare=True)
        session.post.assert_not_called()

    def test_ids_refused_with_exclusions(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="cannot be combined"):
            client.delete_activities(ids=["a_b"], exclude_name=["x"], spare=True)
        with pytest.raises(VolcaError, match="cannot be combined"):
            client.delete_activities(ids=["a_b"], exclude_location=["FR"], spare=True)
        session.post.assert_not_called()


# ---------------------------------------------------------------------------
# copy
# ---------------------------------------------------------------------------


class TestCopy:
    def test_url_and_default_db(self, mocked_client):
        client, session = mocked_client
        _ok(session, {"success": True, "message": "copied", "database": None})
        client.copy_database("clone")
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/testdb/copy/clone"

    def test_explicit_db_override(self, mocked_client):
        client, session = mocked_client
        _ok(session, {"success": True, "message": "ok"})
        client.copy_database("clone", db_name="other")
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/other/copy/clone"

    def test_in_band_failure_raises(self, mocked_client):
        client, session = mocked_client
        _ok(session, {"success": False, "message": "already exists"})
        with pytest.raises(VolcaError, match="already exists"):
            client.copy_database("clone")


# ---------------------------------------------------------------------------
# relink
# ---------------------------------------------------------------------------


class TestRelink:
    def test_body_and_url(self, mocked_client):
        client, session = mocked_client
        _ok(
            session,
            {
                "dbName": "testdb",
                "unresolvedBefore": 10,
                "unresolvedAfter": 2,
                "crossDBLinks": 8,
                "dependsOn": ["ecoinvent-3.9"],
            },
        )
        result = client.relink("ecoinvent-3.9", "src,dst\nfoo,bar\n")
        assert result["unresolvedAfter"] == 2
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/testdb/relink"
        body = session.post.call_args[1]["json"]
        assert body == {"depDb": "ecoinvent-3.9", "mappingCsv": "src,dst\nfoo,bar\n"}

    def test_from_file_reads_text(self, mocked_client, tmp_path):
        client, session = mocked_client
        _ok(session, {"dbName": "testdb", "unresolvedBefore": 0,
                      "unresolvedAfter": 0, "crossDBLinks": 0, "dependsOn": []})
        csv = tmp_path / "map.csv"
        csv.write_text("src,dst\nfoo,bar\n", encoding="utf-8")
        client.relink_from_file("dep", str(csv))
        body = session.post.call_args[1]["json"]
        assert body == {"depDb": "dep", "mappingCsv": "src,dst\nfoo,bar\n"}


# ---------------------------------------------------------------------------
# dependencies
# ---------------------------------------------------------------------------


class TestDependencies:
    def test_add_dependency_url(self, mocked_client):
        client, session = mocked_client
        _ok(session, {"dependsOn": ["dep"]})
        client.add_dependency("dep")
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/testdb/add-dependency/dep"

    def test_remove_dependency_url(self, mocked_client):
        client, session = mocked_client
        _ok(session, {"dependsOn": []})
        client.remove_dependency("dep", db_name="other")
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/other/remove-dependency/dep"


# ---------------------------------------------------------------------------
# export
# ---------------------------------------------------------------------------


def _raw(
    session, body: bytes, warnings_header: str | None = None, report: str | None = None
) -> None:
    """Wire the mocked session's POST to return raw export bytes."""
    from tests.conftest import _make_response

    r = _make_response({})
    r.content = body
    r.headers = {}
    if warnings_header is not None:
        r.headers["X-Volca-Export-Warnings"] = warnings_header
    if report is not None:
        r.headers["X-Volca-Export-Report"] = report
    session.post.return_value = r


def _bytes_response(body: bytes):
    from tests.conftest import _make_response

    r = _make_response({})
    r.content = body
    return r


def _at_wire(client, wire: int) -> None:
    """Mark the mocked client as already checked against an engine at ``wire``."""
    client._checked = True
    client._server_wire = wire


class TestExport:
    @pytest.fixture(autouse=True)
    def _engine_at_135(self, mocked_client):
        _at_wire(mocked_client[0], 135)

    def test_returns_raw_bytes(self, mocked_client):
        client, session = mocked_client
        raw = b"PK\x03\x04 zipped db bytes"
        _raw(session, raw)
        out = client.export_database("ecospold2")
        assert out == raw
        url = session.post.call_args[0][0]
        assert url == "http://test.local/api/v1/db/testdb/export"
        assert session.post.call_args[1]["json"] == {"format": "ecospold2"}
        assert session.post.call_args[1]["headers"] == {
            "Accept": "application/octet-stream"
        }

    def test_modified_database_exported_with_its_changes_report(self, mocked_client, monkeypatch):
        from types import SimpleNamespace

        client, session = mocked_client
        monkeypatch.setattr(client, "list_databases", lambda: [SimpleNamespace(name="testdb", keeps_its_changes_report=True)])
        _raw(session, b"x")
        with pytest.warns(UserWarning, match="changes report"):
            client.export_database("ecospold2", metadata=False)
        assert session.post.call_args[1]["json"] == {"format": "ecospold2"}

    def test_file_alone_asked_with_metadata_false(self, mocked_client):
        client, session = mocked_client
        _raw(session, b"x")
        client.export_database("ecospold2", metadata=False)
        assert session.post.call_args[1]["json"] == {"format": "ecospold2", "metadata": False}

    def test_older_engine_asked_for_the_package_by_name(self, mocked_client):
        client, session = mocked_client
        _at_wire(client, 120)
        _raw(session, b"x")
        client.export_database("ecospold2")
        assert session.post.call_args[1]["json"] == {"format": "ecospold2", "package": "ro-crate"}

    def test_engine_that_cannot_package_sends_the_file_alone_and_says_so(self, mocked_client):
        client, session = mocked_client
        _at_wire(client, 40)
        _raw(session, b"x")
        with pytest.warns(UserWarning, match="cannot package an export"):
            client.export_database("ecospold2")
        assert session.post.call_args[1]["json"] == {"format": "ecospold2"}

    def test_package_for_volca_asks_the_package_route(self, mocked_client):
        client, session = mocked_client
        _at_wire(client, 149)
        _raw(session, b"PK")
        assert client.package_database() == b"PK"
        assert session.post.call_args[0][0] == "http://test.local/api/v1/db/testdb/package"

    def test_package_with_its_original_asks_for_it(self, mocked_client):
        client, session = mocked_client
        _at_wire(client, 153)
        with pytest.raises(VolcaError, match="wire revision >= 154"):
            client.package_database(include_original=True)
        session.post.assert_not_called()
        _at_wire(client, 154)
        _raw(session, b"PK")
        assert client.package_database(include_original=True) == b"PK"
        assert session.post.call_args[1]["params"] == {"original": "true"}

    def test_package_without_names_asks_for_each(self, mocked_client):
        client, session = mocked_client
        _at_wire(client, 160)
        with pytest.raises(VolcaError, match="wire revision >= 161"):
            client.package_database(without_authors=["ana"])
        session.post.assert_not_called()
        _at_wire(client, 161)
        _raw(session, b"PK")
        client.package_database(include_original=True, without_authors=["ana", "ben"])
        assert session.post.call_args[1]["params"] == {"original": "true", "without-author": ["ana", "ben"]}
        client.package_database(without_authors="ana")
        assert session.post.call_args[1]["params"] == {"without-author": ["ana"]}

    def test_package_for_volca_refused_by_an_older_engine(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="package_database"):
            client.package_database()
        session.post.assert_not_called()

    def test_package_and_metadata_false_refused_before_request(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="metadata=False"), pytest.warns(DeprecationWarning):
            client.export_database("ecospold2", package="ro-crate", metadata=False)
        session.post.assert_not_called()

    def test_package_by_name_warns_and_asks_the_default(self, mocked_client):
        client, session = mocked_client
        _raw(session, b"x")
        with pytest.warns(DeprecationWarning, match="package="):
            client.export_database("ecospold2", package="ro-crate")
        assert session.post.call_args[1]["json"] == {"format": "ecospold2"}

    def test_unknown_package_refused_before_request(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="unknown package"), pytest.warns(DeprecationWarning):
            client.export_database("ecospold2", package="tarball")
        session.post.assert_not_called()

    def test_package_notes_end_on_the_report_in_the_zip(self, mocked_client):
        import json

        from volca import ExportNoteWarning

        client, session = mocked_client
        report = {"notes": [{"level": "changed", "sentence": "3 inputs link to no supplier.", "items": [], "count": 3}], "omitted": 2}
        _raw(session, b"x", report=urllib.parse.quote(json.dumps(report)))
        with pytest.warns(ExportNoteWarning) as caught:
            client.export_database("ecospold2")
        assert [str(w.message) for w in caught] == [
            "3 inputs link to no supplier.",
            "2 more notes did not fit in the answer",
            "Read EXPORT-REPORT.json in the zip for every note, with its items.",
        ]

    def test_package_without_notes_points_nowhere(self, mocked_client):
        import json
        import warnings

        client, session = mocked_client
        _raw(session, b"x", report=urllib.parse.quote(json.dumps({"notes": [], "omitted": 0})))
        with warnings.catch_warnings():
            warnings.simplefilter("error")
            client.export_database("ecospold2")

    def test_package_notes_naming_nothing_point_nowhere(self, mocked_client):
        import json

        from volca import ExportNoteWarning

        client, session = mocked_client
        report = {"notes": [{"level": "changed", "sentence": "2 saved scenarios are not in the export.", "items": [], "count": 0}], "omitted": 0}
        _raw(session, b"x", report=urllib.parse.quote(json.dumps(report)))
        with pytest.warns(ExportNoteWarning) as caught:
            client.export_database("ecospold2")
        assert [str(w.message) for w in caught] == ["2 saved scenarios are not in the export."]

    def test_document_file_reads_the_database_it_names(self, mocked_client):
        client, session = mocked_client
        session.get.return_value = _bytes_response(b"pdf bytes")
        assert client.document_file("external_docs/report.pdf") == b"pdf bytes"
        assert session.get.call_args[0][0] == "http://test.local/api/v1/db/testdb/files/external_docs/report.pdf"

    def test_format_normalized_before_send(self, mocked_client):
        client, session = mocked_client
        _raw(session, b"x")
        client.export_database("  SimaPro  ")
        assert session.post.call_args[1]["json"] == {"format": "simapro"}

    def test_unknown_format_raises_before_request(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="unknown export format"):
            client.export_database("parquet")
        session.post.assert_not_called()

    def test_http_error_raises(self, mocked_client):
        client, session = mocked_client
        from tests.conftest import _make_response

        session.post.return_value = _make_response(
            {"error": "Database not loaded: testdb"}, status=404
        )
        with pytest.raises(VolcaError, match="not loaded"):
            client.export_database("simapro")

    def test_warnings_header_surfaced(self, mocked_client):
        client, session = mocked_client
        header = urllib.parse.quote("orphan waste in Café crème\nsecond warning")
        _raw(session, b"x", warnings_header=header)
        with pytest.warns(UserWarning) as caught:
            client.export_database("brightway")
        assert [str(w.message) for w in caught] == [
            "orphan waste in Café crème",
            "second warning",
        ]

    def test_report_surfaced_one_warning_per_note_with_its_level(self, mocked_client):
        import json

        from volca import ExportNoteWarning

        client, session = mocked_client
        report = {
            "notes": [
                {"level": "refused", "sentence": "1 name is too long:", "items": ["Ironing"], "count": 1},
                {"level": "rounded", "sentence": "a newer kind of note", "items": [], "count": 0},
            ],
            "omitted": 2,
        }
        _raw(
            session,
            b"x",
            warnings_header=urllib.parse.quote("old line"),
            report=urllib.parse.quote(json.dumps(report)),
        )
        with pytest.warns(ExportNoteWarning) as caught:
            client.export_database("ecospold1", metadata=False)
        assert [(w.message.level, str(w.message)) for w in caught] == [
            ("refused", "1 name is too long:\n  Ironing"),
            ("changed", "a newer kind of note"),
            ("changed", "2 more notes did not fit in the answer"),
        ]
        assert caught[0].message.items == ["Ironing"] and caught[0].message.count == 1

    def test_note_warning_survives_a_copy_and_a_pickle(self):
        import copy
        import pickle

        from volca import ExportNoteWarning

        note = ExportNoteWarning("refused", "1 name is too long:", ["Ironing"], 1)
        for again in (copy.copy(note), pickle.loads(pickle.dumps(note))):
            assert (again.level, again.sentence, again.items, again.count, str(again)) == (
                "refused",
                "1 name is too long:",
                ["Ironing"],
                1,
                "1 name is too long:\n  Ironing",
            )

    def test_report_that_does_not_read_falls_back_on_the_lines(self, mocked_client):
        client, session = mocked_client
        _raw(session, b"x", warnings_header=urllib.parse.quote("first\nsecond"), report="%7Bnot%20json")
        with pytest.warns(UserWarning) as caught:
            client.export_database("ecospold1")
        assert [str(w.message) for w in caught] == ["first", "second"]

    def test_no_header_no_warning(self, mocked_client):
        import warnings as w

        client, session = mocked_client
        _raw(session, b"x")
        with w.catch_warnings():
            w.simplefilter("error")
            client.export_database("ecospold1")

    def test_to_file_writes_bytes(self, mocked_client, tmp_path):
        client, session = mocked_client
        raw = b"hello bytes"
        _raw(session, raw)
        out = tmp_path / "export.csv"
        client.export_to_file("simapro", str(out))
        assert out.read_bytes() == raw

    def test_to_file_writes_the_file_alone_when_asked(self, mocked_client, tmp_path):
        client, session = mocked_client
        _raw(session, b"x")
        client.export_to_file("simapro", str(tmp_path / "export.csv"), metadata=False)
        assert session.post.call_args[1]["json"] == {"format": "simapro", "metadata": False}

    def test_to_file_refuses_the_file_alone_of_a_modified_database(self, mocked_client, monkeypatch, tmp_path):
        from types import SimpleNamespace

        client, session = mocked_client
        monkeypatch.setattr(client, "list_databases", lambda: [SimpleNamespace(name="testdb", keeps_its_changes_report=True)])
        _raw(session, b"PK zip")
        out = tmp_path / "export.csv"
        with pytest.raises(VolcaError, match="changes report"):
            client.export_to_file("simapro", str(out), metadata=False)
        assert not out.exists()
        session.post.assert_not_called()


# ---------------------------------------------------------------------------
# default-db guard
# ---------------------------------------------------------------------------


class TestNoDefaultDb:
    def _client(self):
        return Client(base_url="http://test.local", db="")

    def test_copy_without_db_raises(self):
        with pytest.raises(VolcaError, match="No database specified"):
            self._client().copy_database("clone")

    def test_export_without_db_raises(self):
        with pytest.raises(VolcaError, match="No database specified"):
            self._client().export_database("simapro")


# ---------------------------------------------------------------------------
# authoring activities
# ---------------------------------------------------------------------------


def _cheese(**overrides) -> ActivityInput:
    fields = {
        "name": "cheese, at dairy",
        "location": "FR",
        "product_name": "cheese",
        "product_amount": 1.0,
        "product_unit": "kg",
        "inputs": [TechInput(provider="act_prod", amount=8.0)],
    }
    fields.update(overrides)
    return ActivityInput(**fields)


class TestCreateActivities:
    def test_body_and_url_shape(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=5)
        _ok(session, {"written": ["a_b"], "transient": False, "warnings": []})
        result = client.create_activities([_cheese()])
        assert result["written"] == ["a_b"]
        url = session.post.call_args[0][0]
        assert url.endswith("/api/v1/db/testdb/activities")
        body = session.post.call_args[1]["json"]
        [activity] = body["activities"]
        # The wire speaks camelCase; the client speaks snake_case.
        assert activity["productName"] == "cheese"
        assert activity["productUnit"] == "kg"
        assert activity["inputs"] == [{"provider": "act_prod", "amount": 8.0}]
        # Identity is the engine's to mint, so nothing here names one.
        assert "processId" not in activity and "id" not in activity

    def test_carries_what_the_process_states_about_itself(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=143)
        _ok(session, {"written": ["a_b"], "transient": False, "warnings": []})
        client.create_activities(_cheese(documentation={"Technology": "Pressed."}, edition={"version": "01.00.000"}))
        [activity] = session.post.call_args[1]["json"]["activities"]
        assert activity["documentation"] == [{"name": "Technology", "value": "Pressed."}]
        assert activity["edition"] == [{"name": "version", "value": "01.00.000"}]
        assert "dates" not in activity

    def test_accepts_a_single_activity_as_well_as_a_batch(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=5)
        _ok(session, {"written": ["a_b"], "transient": False, "warnings": []})
        client.create_activities(_cheese())
        assert len(session.post.call_args[1]["json"]["activities"]) == 1

    def test_omits_optional_fields_rather_than_sending_nulls(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=5)
        _ok(session, {"written": ["a_b"], "transient": False, "warnings": []})
        client.create_activities([_cheese()])
        [activity] = session.post.call_args[1]["json"]["activities"]
        assert "unit" not in activity["inputs"][0]
        assert "comment" not in activity["inputs"][0]

    def test_biosphere_line_carries_its_compartment(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=5)
        _ok(session, {"written": ["a_b"], "transient": False, "warnings": ["new flow"]})
        activity = _cheese(
            biosphere=[
                BioExchange.from_name("Nitrous oxide", "air", "Emission", 0.5, "kg"),
                BioExchange.from_id("11111111-2222-3333-4444-555555555555", "Emission", 1.2),
            ]
        )
        client.create_activities([activity])
        [sent] = session.post.call_args[1]["json"]["activities"]
        introduced, existing = sent["biosphere"]
        assert introduced["name"] == "Nitrous oxide"
        assert introduced["compartment"] == "air"
        assert "flow" not in introduced
        assert existing["flow"] == "11111111-2222-3333-4444-555555555555"
        assert "name" not in existing

    def test_never_sent_to_an_engine_that_has_no_such_route(self, mocked_client):
        # An absent route answers 404, which reads exactly like a misspelled
        # database name; refuse before sending rather than let the caller guess.
        client, session = mocked_client
        _version_ok(session, wire=4)
        with pytest.raises(VolcaError, match="wire revision >= 5"):
            client.create_activities([_cheese()])
        session.post.assert_not_called()


class TestReplaceActivity:
    def test_puts_to_the_addressed_process(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=5)
        from tests.conftest import _make_response

        session.put.return_value = _make_response(
            {"written": ["a_b"], "transient": False, "warnings": []}
        )
        client.replace_activity("a_b", _cheese(product_amount=2.0))
        url = session.put.call_args[0][0]
        assert url.endswith("/api/v1/db/testdb/activity/a_b")
        assert session.put.call_args[1]["json"]["productAmount"] == 2.0

    def test_never_sent_to_an_engine_that_has_no_such_route(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=4)
        with pytest.raises(VolcaError, match="wire revision >= 5"):
            client.replace_activity("a_b", _cheese())
        session.put.assert_not_called()

    def test_a_line_with_a_distribution_needs_wire_140(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=139)
        lognormal = Uncertainty("lognormal", geometric_mean=8.0, geometric_sd=1.5)
        with pytest.raises(VolcaError, match="wire revision >= 140"):
            client.replace_activity("a_b", _cheese(inputs=[TechInput(provider="act_prod", amount=8.0, spread=lognormal)]))
        session.put.assert_not_called()


def _factory(**overrides) -> ActivityInput:
    """A sugar factory: its three products and what it takes in, for the whole."""
    fields = {
        "name": "Sugar factory",
        "location": "FR",
        "products": [
            Product("white sugar", 1.0, "kg", price=Price(0.595, "EUR", per="kg"), wet_mass=(1.0, "kg")),
            Product("molasses", 0.253, "kg", price=Price(0.182, "EUR"), dry_mass=(0.75, "kg")),
            Product("dried pulp", 0.373, "kg", price=Price(0.136, "EUR")),
        ],
        "shared_by": "price",
        "inputs": [TechInput(provider="act_prod", amount=6.67)],
    }
    fields.update(overrides)
    return ActivityInput(**fields)


class TestSeveralProducts:
    def test_a_process_is_written_with_its_products_and_what_shares_it(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=167)
        answer = {
            "written": ["f_s", "f_m", "f_p"],
            "wholeProcesses": [{"processId": "f", "products": ["f_s", "f_m", "f_p"]}],
            "transient": False,
            "warnings": [],
        }
        _ok(session, answer)
        assert client.create_activities(_factory()) == answer
        [sent] = session.post.call_args[1]["json"]["activities"]
        assert sent == {
            "name": "Sugar factory",
            "location": "FR",
            "description": [],
            "products": [
                {
                    "name": "white sugar",
                    "amount": 1.0,
                    "unit": "kg",
                    "price": {"amount": 0.595, "unit": "EUR", "per": "kg"},
                    "wetMass": {"amount": 1.0, "unit": "kg"},
                },
                {
                    "name": "molasses",
                    "amount": 0.253,
                    "unit": "kg",
                    "price": {"amount": 0.182, "unit": "EUR"},
                    "dryMass": {"amount": 0.75, "unit": "kg"},
                },
                {"name": "dried pulp", "amount": 0.373, "unit": "kg", "price": {"amount": 0.136, "unit": "EUR"}},
            ],
            "sharedBy": "price",
            "inputs": [{"provider": "act_prod", "amount": 6.67}],
            "biosphere": [],
            "wasteOutputs": [],
        }

    def test_a_process_of_one_product_sends_what_it_always_did(self):
        assert _cheese().to_wire() == {
            "name": "cheese, at dairy",
            "location": "FR",
            "description": [],
            "productName": "cheese",
            "productAmount": 1.0,
            "productUnit": "kg",
            "inputs": [{"provider": "act_prod", "amount": 8.0}],
            "biosphere": [],
            "wasteOutputs": [],
        }

    @pytest.mark.parametrize(
        ("made", "told"),
        [
            (
                {"products": [Product("cheese", 1.0, "kg")]},
                "products is given beside product_name, product_amount or product_unit: state one form or the other",
            ),
            (
                {"product_name": None, "product_amount": None, "product_unit": None},
                "no product is given in full: state product_name, product_amount and product_unit, or products",
            ),
            (
                {"product_unit": None},
                "no product is given in full: state product_name, product_amount and product_unit, or products",
            ),
        ],
    )
    def test_what_a_process_makes_is_stated_in_one_form(self, made, told):
        with pytest.raises(ValueError, match=told):
            _cheese(**made)

    def test_a_key_beside_one_product_is_sent_for_the_engine_to_refuse(self):
        assert _cheese(shared_by="price").to_wire()["sharedBy"] == "price"

    def test_products_are_given_to_a_process_already_there(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=167)
        answer = {"products": ["f_s", "f_m"], "added": 0, "transient": False, "warnings": []}
        _ok(session, answer)
        products = [Product("white sugar", 1.0, "kg", share=80.0), Product("molasses", 0.253, "kg", share=20.0)]
        assert client.set_products("f", products, "shares", note="As the report shares it") == answer
        assert session.post.call_args[0][0].endswith("/api/v1/db/testdb/activity/f/exchanges")
        assert session.post.call_args[1]["json"] == {
            "setProducts": {
                "products": [
                    {"name": "white sugar", "amount": 1.0, "unit": "kg", "share": 80.0},
                    {"name": "molasses", "amount": 0.253, "unit": "kg", "share": 20.0},
                ],
                "sharedBy": "shares",
            },
            "note": "As the report shares it",
        }

    def test_one_product_left_names_no_key(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=167)
        _ok(session, {"products": ["f_s"]})
        client.set_products("f", [Product("white sugar", 1.0, "kg")])
        assert session.post.call_args[1]["json"] == {"setProducts": {"products": [{"name": "white sugar", "amount": 1.0, "unit": "kg"}]}}

    @pytest.mark.parametrize(
        "ask",
        [
            lambda client: client.create_activities(_factory()),
            lambda client: client.create_activities(_cheese(shared_by="price")),
            lambda client: client.replace_activity("f", _factory()),
            lambda client: client.set_products("f", [Product("white sugar", 1.0, "kg")]),
        ],
    )
    def test_products_never_sent_to_an_engine_that_ignores_them(self, mocked_client, ask):
        client, session = mocked_client
        _version_ok(session, wire=166)
        with pytest.raises(VolcaError, match=r"wire revision >= 167.*0\.22\.0"):
            ask(client)
        session.post.assert_not_called()
        session.put.assert_not_called()

    def test_a_process_says_which_whole_it_comes_from(self):
        read = {"processId": "f_s", "activityName": "Sugar factory", "location": "FR", "unit": "kg"}
        whole = ActivityDetail.from_json({"activity": {**read, "wholeProcess": {"processId": "f", "sharedBy": "price"}}})
        assert whole.whole_process == WholeProcess(process_id="f", shared_by="price")
        assert ActivityDetail.from_json({"activity": read}).whole_process is None

    def test_a_process_says_which_recipe_computes_it(self):
        read = {"processId": "f_s", "activityName": "seed cotton production", "location": "IN", "unit": "kg"}
        made = ActivityDetail.from_json({"activity": {**read, "madeBy": {"recipe": "farm", "variant": "IN organic"}}})
        assert made.made_by == RecipeVariant(recipe="farm", variant="IN organic")
        assert ActivityDetail.from_json({"activity": {**read, "madeBy": None}}).made_by is None
        assert ActivityDetail.from_json({"activity": read}).made_by is None

    def test_a_process_says_whether_it_was_written_here(self):
        read = {"processId": "f_s", "activityName": "Sugar factory", "location": "FR", "unit": "kg"}
        said = [ActivityDetail.from_json({"activity": {**read, **says}}).written_here for says in ({"writtenHere": True}, {"writtenHere": False}, {})]
        assert said == [True, False, None]

    def test_a_listed_process_says_whether_it_treats_a_waste(self):
        row = {"processId": "t_w", "activityName": "landfill", "location": "FR", "productName": "waste", "productAmount": 1.0, "productUnit": "kg"}
        assert Activity.from_json({**row, "treatsWaste": True}).treats_waste is True
        assert Activity.from_json(row).treats_waste is None


class TestAuthoringInputTypes:
    def test_a_biosphere_line_must_name_its_flow_exactly_one_way(self):
        # Caught here rather than after a round trip: the engine refuses the
        # same two shapes, but the caller finds out sooner.
        with pytest.raises(ValueError, match="not both and not neither"):
            BioExchange(direction=BioDirection.EMISSION, amount=1.0)
        with pytest.raises(ValueError, match="not both and not neither"):
            BioExchange(
                direction=BioDirection.EMISSION, amount=1.0, flow="f", name="n", compartment="air"
            )

    def test_a_new_flow_needs_a_compartment(self):
        with pytest.raises(ValueError, match="needs a compartment"):
            BioExchange(direction=BioDirection.EMISSION, amount=1.0, name="Nitrous oxide")

    def test_a_new_flow_needs_a_unit(self):
        # The engine refuses this too: a named flow's unit is half its
        # identity, so it cannot be defaulted.
        with pytest.raises(ValueError, match="needs a unit"):
            BioExchange(
                direction=BioDirection.EMISSION, amount=1.0, name="Nitrous oxide", compartment="air"
            )

    def test_direction_is_read_the_way_the_engine_reads_it(self):
        # The engine lowercases the wire value before matching, so the
        # client accepts any casing but always sends the canonical one.
        exchange = BioExchange.from_name("Nitrous oxide", "air", "emission", 0.5, "kg")
        assert exchange.direction is BioDirection.EMISSION
        assert exchange.to_wire()["direction"] == "Emission"

    @pytest.mark.parametrize(
        "retired,current,args",
        [
            ("existing", "from_id", ("11111111-2222-3333-4444-555555555555", "Emission", 1.2)),
            ("introducing", "from_name", ("Nitrous oxide", "air", "Emission", 0.5, "kg")),
        ],
    )
    def test_a_retired_constructor_still_builds_and_says_what_replaced_it(
        self, retired, current, args
    ):
        with pytest.warns(DeprecationWarning, match=f"BioExchange.{current}"):
            built = getattr(BioExchange, retired)(*args)
        assert built == getattr(BioExchange, current)(*args)


class TestEditExchanges:
    def test_body_and_url_shape(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=7)
        _ok(
            session,
            {"removed": [2], "amountsSet": [], "added": 1, "transient": False, "warnings": []},
        )
        result = client.edit_exchanges(
            "a_b",
            remove=[ExchangeSelector.biosphere_flow("f-1")],
            add_inputs=[TechInput(provider="c_d", amount=2.5)],
        )
        assert result["removed"] == [2]
        url = session.post.call_args[0][0]
        assert url.endswith("/api/v1/db/testdb/activity/a_b/exchanges")
        body = session.post.call_args[1]["json"]
        assert body["remove"] == [{"kind": "biosphere", "flow": "f-1"}]
        assert body["addInputs"] == [{"provider": "c_d", "amount": 2.5}]
        # All five lists travel even when empty. The engine reads an absent
        # list as empty; sending them all keeps the body one canonical shape.
        assert body["setAmounts"] == []
        assert body["addBiosphere"] == []
        assert body["addWasteOutputs"] == []

    def test_an_amount_change_nests_its_selector(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=7)
        _ok(
            session,
            {"removed": [], "amountsSet": [1], "added": 0, "transient": True, "warnings": []},
        )
        client.edit_exchanges(
            "a_b",
            set_amounts=[SetAmount(ExchangeSelector.input_from("c_d"), 4.0)],
        )
        body = session.post.call_args[1]["json"]
        assert body["setAmounts"] == [
            {"select": {"kind": "input", "provider": "c_d"}, "amount": 4.0}
        ]

    def test_a_distribution_needs_wire_140(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=139)
        with pytest.raises(VolcaError, match="wire revision >= 140"):
            client.edit_exchanges(
                "a_b",
                set_amounts=[SetAmount(ExchangeSelector.input_from("c_d"), 4.0, remove_spread=True)],
            )
        session.post.assert_not_called()

    def test_a_distribution_travels_with_its_line(self, mocked_client):
        client, session = mocked_client
        lognormal = Uncertainty("lognormal", geometric_mean=4.0, geometric_sd=1.5)
        _version_ok(session, wire=140)
        _ok(session, {"removed": [], "amountsSet": [1, 1], "added": 1, "transient": True, "warnings": []})
        client.edit_exchanges(
            "a_b",
            set_amounts=[
                SetAmount(ExchangeSelector.input_from("c_d"), 4.0, spread=lognormal),
                SetAmount(ExchangeSelector.input_from("e_f"), 2.0, remove_spread=True),
            ],
            add_inputs=[TechInput(provider="c_d", amount=4.0, spread=lognormal)],
        )
        body = session.post.call_args[1]["json"]
        spread = {"distribution": "lognormal", "geometricMean": 4.0, "geometricSd": 1.5}
        assert body["setAmounts"] == [
            {"select": {"kind": "input", "provider": "c_d"}, "amount": 4.0, "spread": spread},
            {"select": {"kind": "input", "provider": "e_f"}, "amount": 2.0, "removeSpread": True},
        ]
        assert body["addInputs"] == [{"provider": "c_d", "amount": 4.0, "spread": spread}]

    def test_an_amount_set_cannot_both_give_and_remove_a_distribution(self):
        with pytest.raises(ValueError, match="not both"):
            SetAmount(
                ExchangeSelector.input_from("c_d"),
                4.0,
                spread=Uncertainty("uniform", minimum=3.0, maximum=5.0),
                remove_spread=True,
            )

    def test_texts_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=56)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "transient": False, "warnings": []})
        client.edit_exchanges("a_b", name="milk, corrected", description=[])
        body = session.post.call_args[1]["json"]
        assert body["setName"] == "milk, corrected"
        # An empty description clears it, so it is sent, not dropped.
        assert body["setDescription"] == []
        assert "setLocation" not in body

    def test_parameters_and_formulas_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=73)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "restated": [], "transient": False, "warnings": []})
        client.edit_exchanges(
            "a_b",
            set_parameters=[
                SetParameter("yield", value=0.8, uncertainty=Uncertainty("uniform", minimum=0.5, maximum=1.0)),
                SetParameter("ratio", formula="2 * yield"),
            ],
            set_formulas=[
                SetFormula(ExchangeSelector.input_from("c_d"), "1 / yield"),
                SetFormula(ExchangeSelector.biosphere_flow("f-1"), None),
            ],
            remove_parameters=["old"],
        )
        body = session.post.call_args[1]["json"]
        assert body["setParameters"] == [
            {"name": "yield", "value": 0.8, "uncertainty": {"distribution": "uniform", "minimum": 0.5, "maximum": 1.0}},
            {"name": "ratio", "formula": "2 * yield"},
        ]
        # A null formula drops the line's formula, so it is sent, not dropped.
        assert body["setFormulas"] == [
            {"select": {"kind": "input", "provider": "c_d"}, "formula": "1 / yield"},
            {"select": {"kind": "biosphere", "flow": "f-1"}, "formula": None},
        ]
        assert body["removeParameters"] == ["old"]

    def test_parameters_never_sent_to_an_engine_that_cannot_edit_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=72)
        with pytest.raises(VolcaError, match="wire revision >= 73"):
            client.edit_exchanges("a_b", remove_parameters=["old"])
        session.post.assert_not_called()

    def test_comments_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=163)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "commentsSet": [1, 1], "transient": False, "warnings": []})
        client.edit_exchanges(
            "a_b",
            set_comments=[
                SetComment(ExchangeSelector.input_from("c_d"), "page 9"),
                SetComment(ExchangeSelector.biosphere_flow("f-1"), None),
            ],
        )
        # A null comment takes the line's comment away, so it is sent, not dropped.
        assert session.post.call_args[1]["json"]["setComments"] == [
            {"select": {"kind": "input", "provider": "c_d"}, "comment": "page 9"},
            {"select": {"kind": "biosphere", "flow": "f-1"}, "comment": None},
        ]
        client.edit_exchanges("a_b", name="milk")
        assert "setComments" not in session.post.call_args[1]["json"]

    def test_comments_never_sent_to_an_engine_that_cannot_write_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=162)
        with pytest.raises(VolcaError, match="wire revision >= 163"):
            client.edit_exchanges("a_b", set_comments=[SetComment(ExchangeSelector.input_from("c_d"), "page 9")])
        session.post.assert_not_called()

    def test_prices_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=84)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "pricesSet": [1, 1], "transient": False, "warnings": []})
        client.edit_exchanges("a_b", set_prices=[SetPrice("p-1", 0.42, "EUR2005"), SetPrice("p-2", None)])
        # A null price removes it, so it is sent, not dropped.
        assert session.post.call_args[1]["json"]["setPrices"] == [
            {"product": "p-1", "price": {"amount": 0.42, "unit": "EUR2005"}},
            {"product": "p-2", "price": None},
        ]
        client.edit_exchanges("a_b", name="milk")
        assert "setPrices" not in session.post.call_args[1]["json"]

    def test_a_price_names_its_currency(self):
        with pytest.raises(ValueError, match="names its currency"):
            SetPrice("p-1", 0.42)

    def test_prices_never_sent_to_an_engine_that_cannot_keep_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=83)
        with pytest.raises(VolcaError, match="wire revision >= 84"):
            client.edit_exchanges("a_b", set_prices=[SetPrice("p-1", 0.42, "EUR2005")])
        session.post.assert_not_called()

    def test_dry_masses_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=87)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "dryMassesSet": [1, 1], "transient": False, "warnings": []})
        client.edit_exchanges("a_b", set_dry_masses=[SetDryMass("p-1", 0.5915), SetDryMass("p-2", None)])
        assert session.post.call_args[1]["json"]["setDryMasses"] == [
            {"product": "p-1", "dryMass": {"amount": 0.5915, "unit": "kg"}},
            {"product": "p-2", "dryMass": None},
        ]
        client.edit_exchanges("a_b", name="milk")
        assert "setDryMasses" not in session.post.call_args[1]["json"]

    def test_a_dry_mass_is_above_zero(self):
        with pytest.raises(ValueError, match="above zero"):
            SetDryMass("p-1", 0)

    def test_wet_masses_travel_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=89)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "wetMassesSet": [1], "transient": False, "warnings": []})
        client.edit_exchanges("a_b", set_wet_masses=[SetWetMass("p-1", 0.92), SetWetMass("p-2", None)])
        assert session.post.call_args[1]["json"]["setWetMasses"] == [
            {"product": "p-1", "wetMass": {"amount": 0.92, "unit": "kg"}},
            {"product": "p-2", "wetMass": None},
        ]

    def test_what_a_process_states_about_itself_travels_only_when_stated(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=143)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "textsSet": [], "transient": False, "warnings": []})
        client.edit_exchanges(
            "a_b",
            set_documentation={"Technology": "Dried.", "Sampling": None},
            set_dates={"created": date(2025, 11, 2)},
            set_edition={"referenceYear": 2025},
        )
        body = session.post.call_args[1]["json"]
        assert body["setDocumentation"] == [{"name": "Technology", "value": "Dried."}, {"name": "Sampling", "value": None}]
        assert body["setDates"] == [{"name": "created", "value": "2025-11-02"}]
        assert body["setEdition"] == [{"name": "referenceYear", "value": "2025"}]
        assert "setClassifications" not in body

    def test_what_a_process_states_about_itself_is_never_sent_to_an_engine_that_ignores_it(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=142)
        with pytest.raises(VolcaError, match="wire revision >= 143"):
            client.edit_exchanges("a_b", set_classifications={"ISIC": "1050"})
        with pytest.raises(VolcaError, match="wire revision >= 143"):
            client.create_activities(_cheese(documentation={"Technology": "Pressed."}))
        session.post.assert_not_called()

    def test_a_quality_rating_travels_as_the_engine_reads_it(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=153)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "textsSet": [], "transient": False, "warnings": []})
        client.edit_exchanges("a_b", set_quality_rating={"inventoryValues.precision": 2.5, "dataConnections.representativeness": "not applicable", "includedDatasets.precision": None})
        assert session.post.call_args[1]["json"]["setQualityRating"] == [
            {"name": "inventoryValues.precision", "value": "2.5"},
            {"name": "dataConnections.representativeness", "value": "not applicable"},
            {"name": "includedDatasets.precision", "value": None},
        ]

    def test_a_quality_rating_is_never_sent_to_an_engine_that_ignores_it(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=152)
        with pytest.raises(VolcaError, match="wire revision >= 153"):
            client.edit_exchanges("a_b", set_quality_rating={"inventoryValues.precision": "2.0"})
        with pytest.raises(VolcaError, match="wire revision >= 153"):
            client.create_activities(_cheese(quality_rating={"inventoryValues.precision": "2.0"}))
        session.post.assert_not_called()

    def test_wet_masses_never_sent_to_an_engine_that_cannot_keep_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=88)
        with pytest.raises(VolcaError, match="wire revision >= 89"):
            client.edit_exchanges("a_b", set_wet_masses=[SetWetMass("p-1", 0.92)])
        session.post.assert_not_called()

    def test_dry_masses_never_sent_to_an_engine_that_cannot_keep_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=86)
        with pytest.raises(VolcaError, match="wire revision >= 87"):
            client.edit_exchanges("a_b", set_dry_masses=[SetDryMass("p-1", 0.5915)])
        session.post.assert_not_called()

    def test_note_travels_with_the_edit(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=79)
        _ok(session, {"removed": [], "amountsSet": [], "added": 0, "transient": False, "warnings": []})
        client.edit_exchanges("a_b", name="milk", note="Measured on site")
        assert session.post.call_args[1]["json"]["note"] == "Measured on site"

    def test_note_never_sent_to_an_engine_that_cannot_keep_it(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=78)
        with pytest.raises(VolcaError, match="wire revision >= 79"):
            client.edit_exchanges("a_b", name="milk", note="Measured on site")
        session.post.assert_not_called()

    def test_texts_never_sent_to_an_engine_that_cannot_restate_them(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=55)
        with pytest.raises(VolcaError, match="wire revision >= 56"):
            client.edit_exchanges("a_b", location="CH")
        session.post.assert_not_called()

    def test_never_sent_to_an_engine_that_has_no_such_route(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=6)
        with pytest.raises(VolcaError, match="wire revision >= 7"):
            client.edit_exchanges("a_b", remove=[ExchangeSelector.biosphere_flow("f-1")])
        session.post.assert_not_called()

    def test_a_line_naming_no_provider_is_selected_by_flow_and_location(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=76)
        _ok(session, {"removed": [], "amountsSet": [1, 2], "added": 0, "transient": False, "warnings": []})
        client.edit_exchanges(
            "a_b",
            set_amounts=[
                SetAmount(ExchangeSelector.input_of_flow("f-1", "FR"), 4.0),
                SetAmount(ExchangeSelector.waste_of_flow("f-2", ""), 1.0),
            ],
        )
        body = session.post.call_args[1]["json"]
        # A location stated as none ("") is sent: it is not "any location".
        assert [a["select"] for a in body["setAmounts"]] == [
            {"kind": "input", "flow": "f-1", "location": "FR"},
            {"kind": "waste", "flow": "f-2", "location": ""},
        ]

    def test_a_selector_by_flow_never_sent_to_an_engine_that_reads_none(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=75)
        with pytest.raises(VolcaError, match="wire revision >= 76"):
            client.edit_exchanges("a_b", remove=[ExchangeSelector.input_of_flow("f-1")])
        session.post.assert_not_called()

    def test_a_selector_names_the_key_its_kind_calls_for(self):
        # Caught before the round trip: the engine refuses the same shapes.
        with pytest.raises(ValueError, match="names its provider"):
            ExchangeSelector(kind="input", provider="c_d", flow="f-1")
        with pytest.raises(ValueError, match="names its provider"):
            ExchangeSelector(kind="input", provider="c_d", location="FR")
        with pytest.raises(ValueError, match="names its flow"):
            ExchangeSelector(kind="biosphere", provider="c_d")
        with pytest.raises(ValueError, match="unknown selector kind"):
            ExchangeSelector(kind="product", provider="c_d")


class TestEditActivities:
    def test_sends_each_edit_with_its_process_and_the_note_once(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=107)
        _ok(session, {"edited": [], "transient": False, "warnings": []})
        client.edit_activities(
            [
                ActivityEdit("a_b", set_amounts=[SetAmount(ExchangeSelector.biosphere_flow("f-1"), 0.2)]),
                ActivityEdit("c_d", name="milk, corrected"),
            ],
            note="Measured on site",
        )
        url = session.post.call_args[0][0]
        assert url.endswith("/api/v1/db/testdb/activities/exchanges")
        body = session.post.call_args[1]["json"]
        assert body["note"] == "Measured on site"
        assert [e["processId"] for e in body["edits"]] == ["a_b", "c_d"]
        # Each edit is the body edit_exchanges sends for that activity.
        assert body["edits"][0]["setAmounts"] == [{"select": {"kind": "biosphere", "flow": "f-1"}, "amount": 0.2}]
        assert body["edits"][1]["setName"] == "milk, corrected"
        assert body["edits"][1]["remove"] == []
        assert "note" not in body["edits"][0]

    def test_never_sent_to_an_engine_that_cannot_edit_several(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=106)
        with pytest.raises(VolcaError, match="wire revision >= 107"):
            client.edit_activities([ActivityEdit("a_b", name="milk")])
        session.post.assert_not_called()

    def test_refuses_an_empty_batch(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(ValueError, match="at least one"):
            client.edit_activities([])
        session.post.assert_not_called()


class TestSupplyMissingProduct:
    def test_sends_the_product_the_provider_and_the_note(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=109)
        _ok(session, {"edited": [], "transient": False, "warnings": []})
        client.supply_missing_product("barley", "a_b", supplier_activity="barley production", note="Local mill")
        url = session.post.call_args[0][0]
        assert url.endswith("/api/v1/db/testdb/missing-suppliers/supply")
        body = session.post.call_args[1]["json"]
        assert body == {"product": "barley", "provider": "a_b", "supplierActivity": "barley production", "note": "Local mill"}

    def test_leaves_out_a_supplier_activity_not_given(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=109)
        _ok(session, {"edited": [], "transient": False, "warnings": []})
        client.supply_missing_product("barley", "a_b")
        assert "supplierActivity" not in session.post.call_args[1]["json"]

    def test_never_sent_to_an_engine_that_cannot_supply(self, mocked_client):
        client, session = mocked_client
        _version_ok(session, wire=108)
        with pytest.raises(VolcaError, match="wire revision >= 109"):
            client.supply_missing_product("barley", "a_b")
        session.post.assert_not_called()


# ---------------------------------------------------------------------------
# set_display_name
# ---------------------------------------------------------------------------


class TestSetDisplayName:
    def test_a_name_travels_as_a_json_string(self, mocked_client):
        from tests.conftest import _make_response

        client, session = mocked_client
        client._checked = True
        client._server_wire = 92
        session.put.return_value = _make_response("Cheeses")
        assert client.set_display_name("Cheeses") == "Cheeses"
        call = session.put.call_args
        assert call[0][0] == "http://test.local/api/v1/db/testdb/display-name"
        assert call[1]["json"] == "Cheeses"


class TestSetDescription:
    def test_a_description_travels_as_a_json_string(self, mocked_client):
        from tests.conftest import _make_response

        client, session = mocked_client
        client._checked = True
        client._server_wire = 94
        session.put.return_value = _make_response("Pressed cheeses")
        assert client.set_description("Pressed cheeses") == "Pressed cheeses"
        call = session.put.call_args
        assert call[0][0] == "http://test.local/api/v1/db/testdb/description"
        assert call[1]["json"] == "Pressed cheeses"

    def test_none_clears_it(self, mocked_client):
        from tests.conftest import _make_response

        client, session = mocked_client
        client._checked = True
        client._server_wire = 94
        session.put.return_value = _make_response(None)
        assert client.set_description(None) is None
        assert session.put.call_args[1]["json"] is None


# ---------------------------------------------------------------------------
# set_release
# ---------------------------------------------------------------------------


class TestSetRelease:
    @staticmethod
    def _put(client, session, release):
        from tests.conftest import _make_response

        client._checked = True
        client._server_wire = 48
        session.put.return_value = _make_response(release)
        client.set_release(release)
        return session.put.call_args

    def test_a_release_travels_as_its_json(self, mocked_client):
        client, session = mocked_client
        call = self._put(client, session, {"name": "base", "version": "1.0"})
        assert call[0][0] == "http://test.local/api/v1/db/testdb/release"
        assert call[1]["data"] == '{"name": "base", "version": "1.0"}'

    def test_clearing_sends_a_literal_null(self, mocked_client):
        client, session = mocked_client
        call = self._put(client, session, None)
        assert call[1]["data"] == "null"
        assert call[1]["headers"] == {"Content-Type": "application/json"}


def _every_option_request() -> dict:
    """The request the engine's own suite reads too: one source of truth for the wire spelling."""
    import json
    from pathlib import Path

    path = Path(__file__).resolve().parents[2] / "test-data" / "export-requests" / "ilcd-every-option.json"
    if not path.exists():
        pytest.skip("engine source not alongside; nothing to compare against")
    return json.loads(path.read_text())


class TestExportOptions:
    @pytest.fixture(autouse=True)
    def _engine_at_138(self, mocked_client):
        _at_wire(mocked_client[0], 138)

    def test_every_option_sent_as_the_engine_reads_it(self, mocked_client):
        from volca import (
            AggregateScores,
            Aggregates,
            ComplianceDeclarations,
            DatabaseTarget,
            DatasetContact,
            DatasetReview,
            FlowListTarget,
            LifeCycleModels,
            MethodCollectionTarget,
            ParameterValue,
            PrimaryProfile,
            ReviewQuality,
            ReviewRating,
            ReviewReport,
        )

        client, session = mocked_client
        _raw(session, b"x")
        process = "aa000001-0000-0000-0000-000000000000_product-a-uuid"
        owner = DatasetContact("Data owner", "owner@example.org")
        client.export_database(
            "ilcd",
            flows_like=[MethodCollectionTarget("EF-3.1"), FlowListTarget("fixture"), DatabaseTarget("agribalyse")],
            software="openLCA",
            aggregates=Aggregates(
                [process],
                AggregateScores("EF-3.1", LifeCycleModels([ParameterValue("weight", 0.4, process), ParameterValue("yield", 2.5)]), unit_scores=True),
            ),
            declarations=ComplianceDeclarations(
                owner,
                PrimaryProfile(
                    "3.1",
                    "pef-method",
                    DatasetReview(
                        "independent-external",
                        [DatasetContact("First reviewer", "reviewer@example.org"), DatasetContact("Data owner")],
                        ReviewReport("Review of the data", "https://example.org/review.pdf"),
                        ReviewQuality(
                            ReviewRating("very-good", 1),
                            ReviewRating("good", 2),
                            ReviewRating("fair", 3),
                            ReviewRating("good", 2),
                            ReviewRating("good", 2.25),
                        ),
                    ),
                ),
            ),
        )
        assert session.post.call_args[1]["json"] == _every_option_request()

    def test_a_review_under_the_environmental_footprint_4_states_no_quality(self):
        from volca import DatasetContact, DatasetReview, PrimaryProfile, ReviewReport

        review = DatasetReview("independent-external", [DatasetContact("First reviewer")], ReviewReport("Review of the data"))
        assert "quality" not in PrimaryProfile("4.0", "pef-method", review).to_wire()["primary"]["review"]

    def test_one_target_sent_as_an_object_an_older_engine_reads(self, mocked_client):
        from volca import MethodCollectionTarget

        client, session = mocked_client
        _at_wire(client, 131)
        _raw(session, b"x")
        client.export_database("ilcd", flows_like=MethodCollectionTarget("EF-3.1"))
        assert session.post.call_args[1]["json"] == {"format": "ilcd", "flowsLike": {"methodCollection": "EF-3.1"}, "package": "ro-crate"}

    def test_aggregates_without_scores_send_the_processes_alone(self, mocked_client):
        from volca import Aggregates

        client, session = mocked_client
        _raw(session, b"x")
        client.export_database("ilcd", aggregates=Aggregates(["p"]))
        assert session.post.call_args[1]["json"] == {"format": "ilcd", "aggregates": {"processes": ["p"]}}

    @pytest.mark.parametrize(
        ("wire", "options"),
        [
            (130, lambda v: {"flows_like": v.MethodCollectionTarget("EF-3.1")}),
            (132, lambda v: {"flows_like": [v.MethodCollectionTarget("EF-3.1"), v.FlowListTarget("x")]}),
            (134, lambda v: {"software": "openLCA"}),
            (135, lambda v: {"aggregates": v.Aggregates(["p"])}),
            (136, lambda v: {"declarations": v.ComplianceDeclarations(v.DatasetContact("o"), v.SupportingProfile("3.1"))}),
            (137, lambda v: {"aggregates": v.Aggregates(["p"]), "flows_like": v.MethodCollectionTarget("EF-3.1")}),
        ],
    )
    def test_each_option_refused_by_an_engine_one_revision_short(self, mocked_client, wire, options):
        import volca

        client, session = mocked_client
        _at_wire(client, wire)
        with pytest.raises(VolcaError, match="needs engine wire revision"):
            client.export_database("ilcd", **options(volca))
        session.post.assert_not_called()

    def test_aggregates_and_declarations_refused_outside_ilcd(self, mocked_client):
        from volca import Aggregates

        client, session = mocked_client
        with pytest.raises(VolcaError, match="ILCD export only"):
            client.export_database("ecospold2", aggregates=Aggregates(["p"]))
        session.post.assert_not_called()

    def test_empty_target_list_refused_before_request(self, mocked_client):
        client, session = mocked_client
        with pytest.raises(VolcaError, match="at least one target"):
            client.export_database("ilcd", flows_like=[])
        session.post.assert_not_called()

    def test_empty_process_list_and_unknown_level_refused_by_the_types(self):
        from volca import Aggregates, ReviewRating

        with pytest.raises(ValueError, match="at least one"):
            Aggregates([])
        with pytest.raises(ValueError, match="very-good"):
            ReviewRating("great", 1)

    def test_file_alone_under_other_names_refused_before_request(self, mocked_client, tmp_path):
        from volca import MethodCollectionTarget

        client, session = mocked_client
        with pytest.raises(VolcaError, match="renaming report"):
            client.export_to_file("ilcd", str(tmp_path / "out.zip"), metadata=False, flows_like=MethodCollectionTarget("EF-3.1"))
        session.post.assert_not_called()
