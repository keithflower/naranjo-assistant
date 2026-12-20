#!/usr/bin/env python3
"""Build a searchable file of US vaccine labels from DailyMed.

openFDA's drug label API doesn't include vaccines, and DailyMed's web service
can't be called from a web page (no CORS). So the deploy workflow runs this
script at build time and publishes the result with the site; the app searches
it in the browser when a product looks like a vaccine or openFDA finds nothing.

Output (default public/data/vaccine-labels.json):
  {"generated": "...", "source": "...", "count": N,
   "labels": [{"openfda": {"brand_name": [...], "generic_name": [...]},
               "set_id": ..., "effective_time": "YYYYMMDD", "title": ...,
               "boxed_warning": [text], "warnings_and_cautions": [text],
               "warnings": [...], "precautions": [...],
               "adverse_reactions": [...], "drug_interactions": [...]}]}
Labels use the same field names as openFDA, so the app treats both alike.

Standard library only. Usage:
  python3 scripts/build_vaccine_labels.py [output.json] [--limit N]
"""
import datetime
import json
import re
import sys
import time
import urllib.parse
import urllib.request
import xml.etree.ElementTree as ET

BASE = "https://dailymed.nlm.nih.gov/dailymed/services/v2"
VACCINE_DOCTYPE = "53404-0"          # LOINC document type "VACCINE LABEL"
V3 = "urn:hl7-org:v3"
NS = {"v3": V3}
# LOINC section codes -> openFDA field names
SECTIONS = {
    "34066-1": "boxed_warning",
    "43685-7": "warnings_and_cautions",
    "34071-1": "warnings",
    "42232-9": "precautions",
    "34084-4": "adverse_reactions",
    "34073-7": "drug_interactions",
}
MAX_CHARS = 60000                    # per section; adverse reaction tables are long
PAUSE_S = 0.15                       # be polite to DailyMed


def get(url, tries=3):
    req = urllib.request.Request(url, headers={"User-Agent": "naranjo-assistant build script"})
    for attempt in range(1, tries + 1):
        try:
            with urllib.request.urlopen(req, timeout=60) as r:
                return r.read()
        except Exception as e:  # network errors, 5xx
            if attempt == tries:
                raise
            print(f"  retry {attempt} for {url}: {e}", file=sys.stderr)
            time.sleep(2 * attempt)


def list_vaccine_labels(limit=None):
    out, page = [], 1
    while True:
        q = urllib.parse.urlencode({"doctype": VACCINE_DOCTYPE, "pagesize": 100, "page": page})
        data = json.loads(get(f"{BASE}/spls.json?{q}"))
        out.extend(data.get("data", []))
        total_pages = int(data.get("metadata", {}).get("total_pages") or 1)
        if page >= total_pages or (limit and len(out) >= limit):
            return out[:limit] if limit else out
        page += 1
        time.sleep(PAUSE_S)


def clean(text):
    return re.sub(r"\s+", " ", text).strip()


def first_text(root, path):
    el = root.find(path, NS)
    return clean("".join(el.itertext())) if el is not None else ""


def names_from_title(title):
    """'FLUZONE HIGH-DOSE (influenza vaccine) injection [Sanofi]' -> brand, generic."""
    m = re.match(r"\s*([^()\[]+?)\s*\(([^)]+)\)", title or "")
    return (m.group(1).strip(), m.group(2).strip()) if m else ("", "")


def parse_label(xml_bytes, listed_title=""):
    root = ET.fromstring(xml_bytes)
    set_el = root.find("v3:setId", NS)
    eff_el = root.find("v3:effectiveTime", NS)
    title = clean(listed_title) or first_text(root, "v3:title")
    brand = first_text(root, ".//v3:manufacturedProduct/v3:manufacturedProduct/v3:name")
    generic = first_text(root, ".//v3:asEntityWithGeneric/v3:genericMedicine/v3:name")
    t_brand, t_generic = names_from_title(title)
    label = {
        "openfda": {"brand_name": [brand or t_brand], "generic_name": [generic or t_generic]},
        "set_id": set_el.get("root") if set_el is not None else "",
        "effective_time": (eff_el.get("value") or "")[:8] if eff_el is not None else "",
        "title": title,
    }
    for sec in root.iter(f"{{{V3}}}section"):
        code_el = sec.find("v3:code", NS)
        field = SECTIONS.get(code_el.get("code") if code_el is not None else None)
        if field and field not in label:          # first (top-level) occurrence wins
            text = clean(" ".join(sec.itertext()))
            if text:
                label[field] = [text[:MAX_CHARS]]
    return label


def main(argv):
    out_path = "public/data/vaccine-labels.json"
    limit = None
    args = list(argv)
    if "--limit" in args:
        i = args.index("--limit")
        limit = int(args[i + 1])
        del args[i:i + 2]
    if args:
        out_path = args[0]

    listed = list_vaccine_labels(limit)
    print(f"DailyMed lists {len(listed)} vaccine labels")
    labels, failed = [], 0
    for i, item in enumerate(listed, 1):
        setid = item.get("setid")
        try:
            lab = parse_label(get(f"{BASE}/spls/{setid}.xml"), item.get("title", ""))
            if any(k in lab for k in SECTIONS.values()):
                labels.append(lab)
        except Exception as e:
            failed += 1
            print(f"  skipped {setid}: {e}", file=sys.stderr)
        if i % 25 == 0:
            print(f"  {i}/{len(listed)}")
        time.sleep(PAUSE_S)

    doc = {
        "generated": datetime.datetime.now(datetime.timezone.utc).isoformat(timespec="seconds"),
        "source": "DailyMed (US National Library of Medicine), vaccine labels",
        "count": len(labels),
        "labels": labels,
    }
    with open(out_path, "w", encoding="utf-8") as f:
        json.dump(doc, f, ensure_ascii=False, separators=(",", ":"))
    print(f"Wrote {len(labels)} labels to {out_path} ({failed} failed)")
    if not labels:
        sys.exit("No vaccine labels could be read")


if __name__ == "__main__":
    main(sys.argv[1:])
