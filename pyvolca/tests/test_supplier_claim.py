"""How a line says which supplier it asks for."""

from __future__ import annotations

import pytest

from volca.types import ClaimKind, SupplierClaim


@pytest.mark.parametrize("database", [None, "background"])
def test_a_recorded_supplier_gives_its_identifier_and_its_database(database: str | None) -> None:
    claim = SupplierClaim.from_json({"tag": "ClaimRecorded", "contents": {"database": database, "activity": "farm-id"}})
    assert claim == SupplierClaim(kind=ClaimKind.RECORDED, value="farm-id", database=database)


def test_a_claim_by_name_names_no_database() -> None:
    claim = SupplierClaim.from_json({"tag": "ClaimByName", "contents": "seed cotton production"})
    assert claim == SupplierClaim(kind=ClaimKind.NAME, value="seed cotton production", database=None)
