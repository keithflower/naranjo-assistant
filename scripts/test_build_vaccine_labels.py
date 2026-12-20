"""Offline test of the DailyMed label parser: python3 scripts/test_build_vaccine_labels.py"""
import sys, os
sys.path.insert(0, os.path.dirname(__file__))
from build_vaccine_labels import parse_label, names_from_title

SAMPLE = b"""<?xml version="1.0" encoding="UTF-8"?>
<document xmlns="urn:hl7-org:v3">
  <setId root="11111111-2222-3333-4444-555555555555"/>
  <effectiveTime value="20250801"/>
  <title>These highlights do not include all the information needed to use FLUZONE HIGH-DOSE</title>
  <component><structuredBody>
    <component><section>
      <code code="48780-1" codeSystem="2.16.840.1.113883.6.1"/>
      <subject><manufacturedProduct><manufacturedProduct>
        <name>Fluzone High-Dose</name>
        <asEntityWithGeneric><genericMedicine><name>Influenza Vaccine</name></genericMedicine></asEntityWithGeneric>
      </manufacturedProduct></manufacturedProduct></subject>
    </section></component>
    <component><section>
      <code code="43685-7" codeSystem="2.16.840.1.113883.6.1"/>
      <title>5 WARNINGS AND PRECAUTIONS</title>
      <component><section>
        <code code="42229-5" codeSystem="2.16.840.1.113883.6.1"/>
        <title>5.1 Guillain-Barr\xc3\xa9 Syndrome</title>
        <text><paragraph>If Guillain-Barr\xc3\xa9 syndrome (GBS) has occurred within 6 weeks of previous influenza vaccination, consider the potential benefits and risks.</paragraph></text>
      </section></component>
    </section></component>
    <component><section>
      <code code="34084-4" codeSystem="2.16.840.1.113883.6.1"/>
      <title>6 ADVERSE REACTIONS</title>
      <text><paragraph>The most common reactions were injection site pain   and myalgia.</paragraph></text>
    </section></component>
  </structuredBody></component>
</document>"""

lab = parse_label(SAMPLE, "FLUZONE HIGH-DOSE (influenza vaccine) injection, suspension [Sanofi Pasteur Inc.]")
assert lab["set_id"] == "11111111-2222-3333-4444-555555555555", lab
assert lab["effective_time"] == "20250801"
assert lab["openfda"] == {"brand_name": ["Fluzone High-Dose"], "generic_name": ["Influenza Vaccine"]}, lab["openfda"]
w = lab["warnings_and_cautions"][0]
assert w.startswith("5 WARNINGS AND PRECAUTIONS 5.1 Guillain-Barré Syndrome If Guillain-Barré"), w
assert "  " not in lab["adverse_reactions"][0]
assert "boxed_warning" not in lab
assert names_from_title("YF-VAX (yellow fever vaccine) injection [Sanofi]") == ("YF-VAX", "yellow fever vaccine")
assert names_from_title("no parentheses") == ("", "")
print("parser OK:", lab["openfda"], "|", w[:80])
