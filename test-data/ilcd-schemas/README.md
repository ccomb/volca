The ILCD Format 1.1 schemas (build 983), unmodified, from the ILCD Format SDK of
the European Commission's JRC, under the licence in
`ILCD_format_and_editor_license.txt`; `xml.xsd` is the W3C schema they import.
`ILCD_SourceDataSet.xsd` and `ILCD_ContactDataSet.xsd` are from the same SDK and build.
`ILCD_LifeCycleModelDataSet.xsd` comes, unmodified but for its line endings,
from the JRC's eILCD SDK 2.1.1, which extends the format with life cycle
models; it imports the common schemas above, of which the SDK ships the same
but for an earlier build of `ILCD_Common_Groups.xsd`.
The ILCD writer's tests validate every exported file against them with
`xmllint`, through `catalog.xml` so that nothing is fetched from the network.

This product includes portions of the ILCD Format and/or the ILCD Editor,
created by the European Commmission's JRC-IES, European Platform on Life Cycle
Assessment together with the KIT, IAI. Copyright (C) 2011, European Commission.
All Rights Reserved.
