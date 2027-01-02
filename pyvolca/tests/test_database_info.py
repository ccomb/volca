from volca.types import DatabaseInfo


def _entry(**extra):
    return {"name": "db", "displayName": "Db", "status": "loaded", "path": "/data/db", **extra}


def test_reads_the_licence_a_database_is_served_under():
    licence = {"kind": "standard", "id": "CC-BY-NC-4.0", "permissions": []}
    assert DatabaseInfo.from_json(_entry(licence=licence)).licence == licence


def test_an_engine_without_a_licence_leaves_it_unknown():
    assert DatabaseInfo.from_json(_entry()).licence is None


def test_reads_which_published_database_it_is():
    release = {"name": "base", "version": "3.12", "systemModel": "cut-off"}
    assert DatabaseInfo.from_json(_entry(release=release)).release == release
    assert DatabaseInfo.from_json(_entry()).release is None


def test_only_data_modifying_an_original_keep_their_changes_report():
    def keeps(modification):
        return DatabaseInfo.from_json(_entry(modification=modification)).keeps_its_changes_report

    assert keeps({"edited": True, "reallocated": False, "original": "agribalyse"})
    assert not keeps({"edited": True, "reallocated": False, "original": None})
    assert not keeps({"edited": False, "reallocated": False, "original": None})
    # An engine older than wire revision 148 names no original: modified data keep it.
    assert keeps({"edited": True, "reallocated": False})


def test_says_why_a_database_has_no_package_for_another_volca():
    assert DatabaseInfo.from_json(_entry(packageRefusal=None)).package_refusal is None
    declared = "Db is declared by this engine's configuration"
    assert DatabaseInfo.from_json(_entry(packageRefusal=declared)).package_refusal == declared
    # An engine older than wire revision 149 makes none.
    assert "no package" in DatabaseInfo.from_json(_entry()).package_refusal


def test_says_what_its_variants_were_made_from_and_why_it_cannot_be_shared():
    sources = [{"database": "theirs", "licence": {"kind": "own", "text": "Ours."}}]
    refusal = "db holds variants made from theirs. The licence of theirs does not allow downloading it."
    info = DatabaseInfo.from_json(_entry(copiedFrom=sources, sharingRefusal=refusal))
    assert (info.copied_from, info.sharing_refusal) == (sources, refusal)
    assert DatabaseInfo.from_json(_entry()).copied_from is None


def test_says_whether_the_package_carries_the_databases_own_files():
    assert DatabaseInfo.from_json(_entry(packageItsFiles=True)).package_its_files is True
    # An engine older than wire revision 160 packages the changes alone.
    assert DatabaseInfo.from_json(_entry()).package_its_files is False


def test_reads_what_a_work_package_asked_for_and_what_stands_for_it_here():
    asked = {"name": "ei-391", "release": {"name": "base", "version": "3.9.1", "systemModel": "cut-off"}}
    arrival = {"origin": None, "depends": [{"asked": asked, "here": "ecoinvent"}]}
    assert DatabaseInfo.from_json(_entry(arrival=arrival)).arrival == arrival
    assert DatabaseInfo.from_json(_entry()).arrival is None
