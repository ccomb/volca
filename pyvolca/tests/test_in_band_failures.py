"""A failed load or unload raises, whatever engine answers it.

Engines now answer a failure with an HTTP error, which ``_json`` raises on.
Older ones answered 200 with the failure in the body; read as a result, a
load that never happened looked like one that did.
"""

from __future__ import annotations

import textwrap
import tomllib
from unittest import mock

import pytest

from volca.client import Client, VolcaError


@pytest.fixture()
def client() -> Client:
    return Client(base_url="http://test.local")


def test_load_database_raises_on_an_in_band_failure(client):
    client._call = mock.Mock(return_value={"tag": "LoadFailed", "error": "Database not found: nope"})  # type: ignore[method-assign]
    with pytest.raises(VolcaError, match="Database not found: nope"):
        client.load_database("nope")


def test_unload_database_raises_on_an_in_band_failure(client):
    client._call = mock.Mock(return_value={"success": False, "message": "Database not loaded: nope"})  # type: ignore[method-assign]
    with pytest.raises(VolcaError, match="Database not loaded: nope"):
        client.unload_database("nope")


def test_derive_database_raises_on_an_in_band_failure(client):
    client._require_wire = mock.Mock()  # type: ignore[method-assign]
    client._call = mock.Mock(return_value={"tag": "LoadFailed", "error": "the key divides no block"})  # type: ignore[method-assign]
    with pytest.raises(VolcaError, match="divides no block"):
        client.derive_database("x-parent", parent=True, db_name="x")


def test_create_database_sends_its_dependencies_in_the_body(client):
    client._require_wire = mock.Mock()  # type: ignore[method-assign]
    client._call = mock.Mock(return_value={"tag": "LoadSucceeded", "database": {"name": "lyocell"}})  # type: ignore[method-assign]
    client.create_database("Lyocell", ["mill"])
    client._call.assert_called_once_with("create_database", new_name="Lyocell", body={"depends": ["mill"]})


def test_create_database_with_no_dependency_needs_revision_165(client):
    client._checked, client._server_wire = True, 164
    client._call = mock.Mock(return_value={"tag": "LoadSucceeded", "database": {"name": "kiln"}})  # type: ignore[method-assign]
    with pytest.raises(VolcaError, match="wire revision >= 165"):
        client.create_database("kiln", [])
    client._call.assert_not_called()
    client.create_database("Lyocell", ["mill"])
    client._server_wire = 165
    client.create_database("kiln", [])
    assert client._call.call_args.kwargs["body"] == {"depends": []}


def test_create_database_raises_on_an_in_band_failure(client):
    client._require_wire = mock.Mock()  # type: ignore[method-assign]
    client._call = mock.Mock(return_value={"tag": "LoadFailed", "error": "Load nope first"})  # type: ignore[method-assign]
    with pytest.raises(VolcaError, match="Load nope first"):
        client.create_database("lyocell", ["nope"])


def test_derive_database_still_takes_the_allocation_it_took_before(client):
    client._require_wire = mock.Mock()  # type: ignore[method-assign]
    client._call = mock.Mock(return_value={"tag": "LoadSucceeded", "database": {}, "deps": []})  # type: ignore[method-assign]
    with pytest.warns(DeprecationWarning, match="parent=True"):
        client.derive_database("x-parent", "none", "x")
    assert client._call.call_args.kwargs["body"] == {"parent": True}
    with pytest.raises(VolcaError, match="no longer read from the files"):
        client.derive_database("x-price", "price", "x")


def test_the_documented_system_model_reads_as_toml():
    doc = Client.derive_database.__doc__ or ""
    example = doc.split("::", 1)[1].split("Give one", 1)[0]
    model = tomllib.loads(textwrap.dedent(example))
    assert model["allocation"]["exceptions"][0]["classification"]["value"] == "Agricultural\\Food\\Cheese production"


def test_a_successful_load_is_returned(client):
    answer = {"tag": "LoadSucceeded", "database": {"name": "db"}, "deps": []}
    client._call = mock.Mock(return_value=answer)  # type: ignore[method-assign]
    assert client.load_database("db") == answer


def test_the_former_name_of_the_error_still_catches_it():
    from volca import VoLCAError, VolcaError

    assert VoLCAError is VolcaError
