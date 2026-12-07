#!/usr/bin/env python3
"""Build the TouchDesigner OSC show file from its expression sources.

The show's Shared Functions, Global Setup and Global Shutdown expressions live
in doc/modules/ROOT/examples/touchdesigner-osc-*.clj, where the user guide
includes them. This packs them into doc/modules/ROOT/attachments/TouchDesignerOSC.bls,
the show file the guide offers for download.

Usage: build_touchdesigner_osc_show.py [--check]
  --check  exit 1 if the committed show file doesn't match the sources
"""

import io
import json
import pathlib
import sys
import zipfile

ROOT = pathlib.Path(__file__).resolve().parents[2]
EXAMPLES = ROOT / "doc/modules/ROOT/examples"
SHOW = ROOT / "doc/modules/ROOT/attachments/TouchDesignerOSC.bls"

EXPRESSIONS = {
    "shared": "touchdesigner-osc-shared.clj",
    "setup": "touchdesigner-osc-setup.clj",
    "shutdown": "touchdesigner-osc-shutdown.clj",
}


def edn_string(text):
    # JSON string escaping (\" \\ \n \t) is also valid in Clojure string literals.
    return json.dumps(text, ensure_ascii=False)


def contents_edn():
    expressions = "\n".join(
        f"               :{kind} {edn_string((EXAMPLES / name).read_text(encoding='utf-8'))}"
        for kind, name in EXPRESSIONS.items()
    ).lstrip()
    return (
        "{:type :beat-link-trigger.show/show,\n"
        " :version 2,\n"
        ' :enabled "Always",\n'
        " :expressions {" + expressions + "}}\n"
    )


def build():
    buffer = io.BytesIO()
    with zipfile.ZipFile(buffer, "w", zipfile.ZIP_DEFLATED) as show:
        # A fixed timestamp keeps the file identical when the sources are.
        entry = zipfile.ZipInfo("contents.edn", date_time=(2026, 1, 1, 0, 0, 0))
        entry.compress_type = zipfile.ZIP_DEFLATED
        show.writestr(entry, contents_edn().encode("utf-8"))
    return buffer.getvalue()


def committed_contents():
    with zipfile.ZipFile(SHOW) as show:
        return show.read("contents.edn").decode("utf-8")


def main():
    data = build()
    if "--check" in sys.argv[1:]:
        # Compare what's inside: zip bytes vary with the zlib version.
        if not SHOW.exists() or committed_contents() != contents_edn():
            print(f"{SHOW.relative_to(ROOT)} is out of date; run {pathlib.Path(__file__).name}", file=sys.stderr)
            return 1
        print(f"{SHOW.relative_to(ROOT)} matches its sources")
        return 0
    SHOW.write_bytes(data)
    print(f"Wrote {SHOW.relative_to(ROOT)}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
