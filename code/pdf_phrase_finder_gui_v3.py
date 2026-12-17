import csv
import os
import queue
import re
import threading
import tkinter as tk
from bisect import bisect_right
from datetime import datetime
from tkinter import filedialog, messagebox, ttk

from pypdf import PdfReader

# ---------------------------------------------------------------------------
# Heading names (case-insensitive). Add your own as needed.
# ---------------------------------------------------------------------------
INTRO_HEADINGS = ["Introduction", "Background"]

AFTER_INTRO_HEADINGS = [
    "Materials and Methods", "Material and Methods", "Methods and Materials",
    "Methods", "Methodology", "Experimental", "Experimental Section",
    "Experimental Procedures", "Study Area", "Study Site", "Study Design",
    "Data and Methods", "Theory", "Model", "Patients and Methods",
    "Participants", "Results", "Literature Review", "Related Work",
]

END_HEADINGS = [
    "References", "Reference List", "Bibliography", "Literature Cited",
    "Works Cited", "Cited Literature",
]

BIBLIO_LINE_PATTERNS = [
    r"doi\.org", r"\bdoi:\s*10\.", r"https?://", r"©", r"\bISSN\b",
    r"^\s*(Received|Accepted|Published|Available online|Revised)\b",
    r"All rights reserved", r"Downloaded from",
]

# Headings that end a funding/acknowledgement block
SECTION_STOP_HEADINGS = END_HEADINGS + [
    "Conflict of Interest", "Conflicts of Interest", "Competing Interests",
    "Declaration of Competing Interest", "Declaration of Interest",
    "Declarations of Interest", "Author Contributions", "Authors' Contributions",
    "Author Contribution", "CRediT authorship contribution statement",
    "Data Availability", "Data Availability Statement", "Ethics Statement",
    "Ethical Approval", "Supplementary Material", "Supplementary Materials",
    "Appendix", "Notes", "Disclosure", "Disclosures", "Declarations",
]

# Every heading name used to label the "Section" of a match
SECTION_LABEL_HEADINGS = list(dict.fromkeys(
    INTRO_HEADINGS + AFTER_INTRO_HEADINGS + SECTION_STOP_HEADINGS + [
        "Abstract", "Summary", "Keywords", "Highlights",
        "Results and Discussion", "Discussion", "Discussions", "Conclusion",
        "Conclusions", "Concluding Remarks", "Limitations", "Implications",
        "Future Work", "Future Directions", "Acknowledgements",
        "Acknowledgments", "Acknowledgement", "Funding", "Funding Information",
        "Financial Support",
        "Discussion and Conclusions",
    ]
))

AFFIL_RE = re.compile(
    r"univers|department|dept\.|institut|college|school|faculty|laborator|"
    r"centre|center|hospital|academy|ministry|agency|council|division|"
    r"observatory|clinic|corporation|company|gmbh|\bltd\b|\binc\.|museum|"
    r"survey|\bUSDA\b|\bNOAA\b|\bNASA\b|station",
    re.IGNORECASE,
)
NOT_AFFIL_RE = re.compile(
    r"research article|original article|review article|short communication|"
    r"open access|contents lists|journal homepage|creative commons|license|"
    r"licence|copyright|permission",
    re.IGNORECASE,
)
CONTACT_RE = re.compile(r"@|corresponding author|correspondence|e-?mail", re.IGNORECASE)

FUNDING_SENTENCE_RE = re.compile(
    r"funded by|funded in part|supported by|supported in part|supported through|"
    r"financial support|financially supported|sponsored by|funding (?:was|were|from|for)|"
    r"received funding|grant (?:no|number|#|nos)|grants? [A-Z]{1,6}[-\s]?\d|"
    r"award (?:no|number|#)|fellowship|scholarship|"
    r"under (?:contract|grant|award|agreement)",
    re.IGNORECASE,
)

FUNDING_HEAD_RE = re.compile(
    r"^\s*(?:\d+\.?\s*)?(funding(?: information| sources?| statement| support)?|"
    r"financial support|sources? of (?:funding|support)|financial disclosure|"
    r"acknowledg(?:e)?ments?|grants?(?: and funding)?)"
    r"\s*(?:[:.\-\u2013\u2014]\s*(.*))?$",
    re.IGNORECASE,
)

PARTICLES = {"van", "von", "de", "der", "den", "da", "di", "du", "la", "le",
             "del", "dos", "das", "bin", "al", "el", "ter", "ten", "st."}

# Sentence boundary: . ! ? followed by whitespace, except after common abbreviations
_ABBREVS = ["no", "No", "nos", "Nos", "al", "Fig", "fig", "Figs", "Dr", "Mr",
            "Mrs", "Ms", "vs", "e.g", "i.e", "approx", "ca", "Eq", "eq", "Ref", "St"]
SENT_SPLIT = re.compile(
    r"(?<=[.!?])" + "".join(rf"(?<!\b{a}\.)" for a in _ABBREVS) + r"\s+"
)


# ---------------------------------------------------------------------------
# PDF reading helpers
# ---------------------------------------------------------------------------
def heading_regex(names):
    alt = "|".join(re.escape(n) for n in names)
    return re.compile(
        rf"^\s*(?:\d+(?:\.\d+)*\.?|[IVX]+\.)?\s*(?:{alt})\s*:?\s*$",
        re.IGNORECASE,
    )


def read_pdf(pdf_path):
    """Return (pages, pdf_metadata_author); pages = list of lists of lines."""
    reader = PdfReader(pdf_path)
    pages = []
    for page in reader.pages:
        text = page.extract_text()
        pages.append(text.splitlines() if text else [])
    meta_author = ""
    try:
        if reader.metadata and reader.metadata.author:
            meta_author = str(reader.metadata.author).strip()
    except Exception:
        pass
    return pages, meta_author


def clean_text(text):
    text = re.sub(r"(\w)-\s+(\w)", r"\1\2", text)
    return re.sub(r"\s+", " ", text).strip()


def to_sentences(lines):
    """Simple sentence list (no page/section tracking). Used for metadata."""
    text = "\n".join(lines)
    text = re.sub(r"(\w)-\n(\w)", r"\1\2", text)
    text = re.sub(r"\s+", " ", text)
    return SENT_SPLIT.split(text)


# ---------------------------------------------------------------------------
# Records: every line tagged with its PDF page and manuscript section
# ---------------------------------------------------------------------------
PAGE_NUM_RE = re.compile(r"^\s*(?:page\s+)?\d{1,4}(?:\s+of\s+\d{1,4})?\s*$", re.IGNORECASE)
NUMBERED_HEADING_RE = re.compile(r"^\s*(\d{1,2}(?:\.\d{1,2})*)\.?\s+([A-Z][^\n]{2,80})$")
RUN_IN_ABSTRACT_RE = re.compile(r"^\s*abstract\s*[:.\-\u2013\u2014]", re.IGNORECASE)


def build_records(pages):
    """One record per non-empty line: {'page', 'text', 'section'}."""
    records = []
    for pno, lines in enumerate(pages, start=1):
        keep = list(lines)
        # drop bare page-number lines at the very top/bottom of the page
        nonempty = [i for i, ln in enumerate(keep) if ln.strip()]
        for i in nonempty[:2] + nonempty[-2:]:
            if PAGE_NUM_RE.match(keep[i]):
                keep[i] = ""
        for ln in keep:
            if ln.strip():
                records.append({"page": pno, "text": ln.strip(), "section": ""})
    return records


def annotate_sections(records):
    """Fill in record['section'] by tracking headings; flag heading lines."""
    sec_re = heading_regex(SECTION_LABEL_HEADINGS)
    major, sub = "Front matter", ""

    def tidy(t):
        t = re.sub(r"^(?:\d+(?:\.\d+)*\.?|[IVX]+\.)\s*", "", t).rstrip(":").strip()
        return t.title() if t.isupper() else t

    for r in records:
        t = r["text"]
        r["heading"] = False
        m = NUMBERED_HEADING_RE.match(t)
        looks_heading = (m and len(t.split()) <= 10 and "," not in t
                         and not t.endswith((".", ";", ":")))
        if looks_heading and "." in m.group(1):
            sub = f"{m.group(1)} {m.group(2).strip()}"      # e.g. "2.1 Study area"
            r["heading"] = True
        elif sec_re.match(t):
            major, sub = tidy(t), ""
            r["heading"] = True
        elif RUN_IN_ABSTRACT_RE.match(t):
            major, sub = "Abstract", ""
        elif looks_heading and m.group(1).isdigit():
            major, sub = m.group(2).strip(), ""             # e.g. "3 Field work"
            r["heading"] = True
        r["section"] = major + (f" > {sub}" if sub else "")


# ---------------------------------------------------------------------------
# Trimming (front matter / Introduction / References)
# ---------------------------------------------------------------------------
def get_body_range(lines):
    """Return (start, end, notes) for the part of the paper to search."""
    notes = []
    intro_re = heading_regex(INTRO_HEADINGS)
    after_re = heading_regex(AFTER_INTRO_HEADINGS)
    end_re = heading_regex(END_HEADINGS)

    start, end = 0, len(lines)

    end_hits = [i for i, ln in enumerate(lines) if end_re.match(ln)]
    if end_hits:
        end = end_hits[-1]
        notes.append(f"Excluded references from '{lines[end].strip()}' onward.")
    else:
        notes.append("WARNING: No References/Bibliography heading found; "
                     "searched to the end of the document.")

    intro_hits = [i for i, ln in enumerate(lines[:end]) if intro_re.match(ln)]
    if intro_hits:
        intro_idx = intro_hits[0]
        after_hits = [i for i in range(intro_idx + 1, end)
                      if after_re.match(lines[i])]
        if after_hits:
            start = after_hits[0]
            notes.append("Excluded front matter and Introduction; search starts at "
                         f"'{lines[start].strip()}'.")
        else:
            start = intro_idx + 1
            notes.append("WARNING: Found Introduction but no following section "
                         "heading; only the heading was skipped.")
    else:
        notes.append("WARNING: No Introduction heading found; "
                     "front matter was NOT removed.")
    return start, end, notes


def build_text(records):
    """Join records into one string; return (text, starts, recs) for offset lookup."""
    buf = ""
    starts, recs = [], []
    for r in records:
        t = r["text"]
        if not t or r.get("heading"):
            continue
        if buf:
            if buf.endswith("-") and len(buf) > 1 and buf[-2].isalnum() and t[0].isalnum():
                buf = buf[:-1]          # re-join a word hyphenated across lines
            else:
                buf += " "
        starts.append(len(buf))
        recs.append(r)
        buf += t
    return buf, starts, recs


def split_spans(text):
    """Sentence (start, end) offsets."""
    spans, last = [], 0
    for m in SENT_SPLIT.finditer(text):
        spans.append((last, m.start()))
        last = m.end()
    spans.append((last, len(text)))
    return [(a, b) for a, b in spans if b > a]


# ---------------------------------------------------------------------------
# Authors / affiliations / funding extraction (heuristic)
# ---------------------------------------------------------------------------
def looks_like_name(piece):
    tokens = piece.split()
    if not 2 <= len(tokens) <= 5:
        return False
    for t in tokens:
        if not re.fullmatch(r"[\w'\u2019\-\.]+", t):
            return False
        if t.lower() not in PARTICLES and not t[0].isupper():
            return False
    return tokens[0][0].isupper() and tokens[-1][0].isupper()


MARKER_RE = re.compile(r"[\d\*\u2020\u2021\u00a7\u00b6\u2016#\u2070\u00b9\u00b2\u00b3"
                       r"\u2074-\u2079\u1d43-\u1d49]+")


def parse_author_line(line):
    if AFFIL_RE.search(line) or NOT_AFFIL_RE.search(line) or CONTACT_RE.search(line):
        return []
    if len(line) > 250 or line.strip().endswith((".", ":")) and len(line) > 120:
        return []
    normalized = re.sub(r"\s+(and|&)\s+", ",", line)
    raw_pieces = [p for p in normalized.split(",") if p.strip()]
    pieces = [MARKER_RE.sub("", p).strip() for p in raw_pieces]
    pieces = [p for p in pieces if p]
    if not pieces:
        return []
    good = [p for p in pieces if looks_like_name(p)]
    if len(pieces) >= 2 and len(good) / len(pieces) >= 0.6:
        return good
    if len(pieces) == 1 and good and MARKER_RE.search(raw_pieces[0]):
        return good
    return []


def front_matter_lines(pages):
    if not pages:
        return []
    stop_re = heading_regex(["Abstract", "Summary", "Introduction"])
    run_in_abstract = re.compile(r"^\s*abstract\b", re.IGNORECASE)
    front = []
    for ln in pages[0][:120]:
        if stop_re.match(ln) or run_in_abstract.match(ln):
            break
        front.append(ln)
    return front


def extract_metadata(pages, meta_author):
    flat = [ln for p in pages for ln in p]
    front = front_matter_lines(pages)
    biblio_re = re.compile("|".join(BIBLIO_LINE_PATTERNS[:1] + [r"©", r"ISSN"]),
                           re.IGNORECASE)

    authors = []
    for ln in front:
        for name in parse_author_line(ln):
            if name not in authors:
                authors.append(name)

    candidates = list(front)
    if pages and pages[0]:
        tail_start = max(len(front), len(pages[0]) - 20)
        candidates += pages[0][tail_start:]
    affiliations, contact = [], []
    prev_ended_with_comma = False
    for ln in candidates:
        s = ln.strip()
        if not s:
            prev_ended_with_comma = False
            continue
        if CONTACT_RE.search(s):
            if s not in contact:
                contact.append(s)
            prev_ended_with_comma = False
            continue
        if (AFFIL_RE.search(s) and not NOT_AFFIL_RE.search(s)
                and not biblio_re.search(s) and len(s) < 250
                and not parse_author_line(s)):
            if prev_ended_with_comma and affiliations:
                affiliations[-1] = affiliations[-1] + " " + s
            elif s not in affiliations:
                affiliations.append(s)
            prev_ended_with_comma = s.endswith(",")
        elif prev_ended_with_comma and affiliations and len(s) < 120:
            affiliations[-1] = affiliations[-1] + " " + s
            prev_ended_with_comma = s.endswith(",")
        else:
            prev_ended_with_comma = False

    stop_re = heading_regex(SECTION_STOP_HEADINGS)
    sections = []
    i = 0
    while i < len(flat):
        m = FUNDING_HEAD_RE.match(flat[i])
        if m:
            label = m.group(1).strip().title()
            collected = [m.group(2)] if m.group(2) else []
            j = i + 1
            while j < len(flat) and len(collected) < 14:
                nxt = flat[j]
                if stop_re.match(nxt) or FUNDING_HEAD_RE.match(nxt):
                    break
                if not nxt.strip() and collected:
                    break
                if nxt.strip():
                    collected.append(nxt.strip())
                j += 1
            text = clean_text(" ".join(collected))
            if text:
                sections.append((label, text))
            i = j
        else:
            i += 1

    end_re = heading_regex(END_HEADINGS)
    end_hits = [k for k, ln in enumerate(flat) if end_re.match(ln)]
    body_end = end_hits[-1] if end_hits else len(flat)
    section_blob = " ".join(t for _, t in sections).lower()
    other = []
    for sent in to_sentences(flat[:body_end]):
        if FUNDING_SENTENCE_RE.search(sent) and len(sent) < 600:
            if sent.lower() not in section_blob and sent not in other:
                other.append(sent)
    other = other[:10]

    return {
        "authors": authors,
        "affiliations": affiliations,
        "contact": contact,
        "front_raw": front,
        "meta_author": meta_author,
        "funding_sections": sections,
        "funding_sentences": other,
    }


def format_metadata(meta):
    out = []
    out.append("-" * 78)
    out.append("AUTHORS & AFFILIATIONS (heuristic extraction; verify against the paper)")
    out.append("-" * 78)
    out.append("Authors detected:")
    if meta["authors"]:
        out.extend(f"  - {a}" for a in meta["authors"])
    else:
        out.append("  (none detected)")
    if meta["meta_author"]:
        out.append(f"PDF metadata 'Author' field: {meta['meta_author']}")
    out.append("Affiliations detected:")
    if meta["affiliations"]:
        out.extend(f"  - {a}" for a in meta["affiliations"])
    else:
        out.append("  (none detected)")
    if meta["contact"]:
        out.append("Correspondence / contact lines:")
        out.extend(f"  - {c}" for c in meta["contact"])
    out.append("Raw front-matter text (for manual checking):")
    raw = [ln for ln in meta["front_raw"] if ln.strip()][:40]
    if raw:
        out.extend(f"  | {ln}" for ln in raw)
    else:
        out.append("  (empty)")

    out.append("")
    out.append("-" * 78)
    out.append("FUNDING / ACKNOWLEDGEMENTS")
    out.append("-" * 78)
    if meta["funding_sections"]:
        for label, text in meta["funding_sections"]:
            out.append(f"[{label}] {text}")
    else:
        out.append("No Funding/Acknowledgements section found.")
    if meta["funding_sentences"]:
        out.append("")
        out.append("Other funding-related sentences found in the text:")
        out.extend(f"  - {s}" for s in meta["funding_sentences"])
    out.append("")
    return "\n".join(out)


def metadata_row(pdf_path, meta):
    funding = [f"[{label}] {text}" for label, text in meta["funding_sections"]]
    funding += meta["funding_sentences"]
    return {
        "File": os.path.basename(pdf_path),
        "Authors": "; ".join(meta["authors"]) or meta["meta_author"],
        "Affiliations": " | ".join(meta["affiliations"]),
        "Correspondence": " | ".join(meta["contact"]),
        "Funding": " | ".join(funding),
    }


# ---------------------------------------------------------------------------
# Phrase search with page + section
# ---------------------------------------------------------------------------
def search_phrases(pdf_name, records, phrases, whole_word):
    """Return (report_lines, match_rows)."""
    text, starts, recs = build_text(records)
    spans = split_spans(text)

    def locate(offset):
        i = bisect_right(starts, offset) - 1
        return recs[max(i, 0)]

    out, rows, summary = [], [], []
    for phrase in phrases:
        escaped = re.escape(phrase)
        if whole_word:
            escaped = rf"\b{escaped}\b"
        pattern = re.compile(escaped, re.IGNORECASE)

        matches = []
        for i, (a, b) in enumerate(spans):
            sentence = text[a:b]
            if not pattern.search(sentence):
                continue
            before = text[spans[i - 1][0]:spans[i - 1][1]] if i > 0 else "[Start of searched text]"
            after = (text[spans[i + 1][0]:spans[i + 1][1]] if i < len(spans) - 1
                     else "[End of searched text]")
            first, last = locate(a), locate(b - 1)
            p1, p2 = first["page"], last["page"]
            page_label = str(p1) if p1 == p2 else f"{p1}-{p2}"
            matches.append({
                "page": page_label, "page_start": p1, "section": first["section"],
                "before": before, "match": sentence, "after": after,
            })
            rows.append({
                "File": pdf_name, "Phrase": phrase, "Page": page_label,
                "Section": first["section"], "Before": before,
                "Match": sentence, "After": after,
            })

        status = "YES" if matches else "NO"
        pages_found = sorted({m["page_start"] for m in matches})
        summary.append((status, phrase, len(matches), pages_found))

        out.append("=" * 78)
        count = f" ({len(matches)} occurrence(s))" if matches else ""
        out.append(f'PHRASE: "{phrase}"  ->  {status}{count}')
        for n, m in enumerate(matches, start=1):
            out.append("-" * 78)
            plural = "Pages" if "-" in m["page"] else "Page"
            out.append(f"[{n}]  {plural} {m['page']}  |  Section: {m['section']}")
            out.append(f"BEFORE: {m['before']}")
            out.append(f"MATCH:  {m['match']}")
            out.append(f"AFTER:  {m['after']}")
        out.append("")

    out.append("=" * 78)
    out.append("SUMMARY")
    for status, phrase, n, pages_found in summary:
        extra = f"  ({n}; PDF page(s) {', '.join(map(str, pages_found))})" if n else ""
        out.append(f"  {status:<3}  {phrase}{extra}")
    out.append("")
    return out, rows


# ---------------------------------------------------------------------------
# Per-PDF processing
# ---------------------------------------------------------------------------
def process_pdf(pdf_path, phrases, whole_word, trim_sections, want_meta):
    """Return (report_text, metadata_row_or_None, match_rows)."""
    name = os.path.basename(pdf_path)
    out = ["#" * 78, f"FILE: {name}", "#" * 78]

    pages, meta_author = read_pdf(pdf_path)
    if not any(ln.strip() for p in pages for ln in p):
        out.append("No extractable text (scanned PDF? OCR is required).\n")
        return "\n".join(out), None, []

    row = None
    if want_meta:
        meta = extract_metadata(pages, meta_author)
        out.append(format_metadata(meta))
        row = metadata_row(pdf_path, meta)

    match_rows = []
    if phrases:
        out.append("-" * 78)
        out.append("PHRASE SEARCH  (page numbers are PDF page numbers, 1 = first page)")
        out.append("-" * 78)

        records = build_records(pages)
        annotate_sections(records)

        if trim_sections:
            start, end, notes = get_body_range([r["text"] for r in records])
            biblio_re = re.compile("|".join(BIBLIO_LINE_PATTERNS), re.IGNORECASE)
            search_recs = [r for r in records[start:end] if not biblio_re.search(r["text"])]
            out.extend(f"[{n}]" for n in notes)
        else:
            search_recs = records
            out.append("[Searching the entire document (no sections excluded).]")
        out.append("")

        lines, match_rows = search_phrases(name, search_recs, phrases, whole_word)
        out.extend(lines)

    return "\n".join(out), row, match_rows


# ---------------------------------------------------------------------------
# GUI
# ---------------------------------------------------------------------------
class App(tk.Tk):
    def __init__(self):
        super().__init__()
        self.title("PDF Phrase Finder")
        self.geometry("940x840")
        self.minsize(740, 660)

        self.pdf_paths = []
        self.report_text = ""
        self.meta_rows = []
        self.match_rows = []
        self.result_queue = queue.Queue()

        self._build_widgets()

    def _build_widgets(self):
        pad = {"padx": 8, "pady": 4}

        pdf_frame = ttk.LabelFrame(self, text="1. PDF file(s)")
        pdf_frame.pack(fill="x", **pad)
        btn_row = ttk.Frame(pdf_frame)
        btn_row.pack(fill="x", padx=6, pady=4)
        ttk.Button(btn_row, text="Add PDF(s)...", command=self.add_pdfs).pack(side="left")
        ttk.Button(btn_row, text="Remove selected", command=self.remove_selected).pack(side="left", padx=6)
        ttk.Button(btn_row, text="Clear", command=self.clear_pdfs).pack(side="left")
        self.pdf_list = tk.Listbox(pdf_frame, height=4, selectmode="extended")
        self.pdf_list.pack(fill="x", padx=6, pady=(0, 6))

        phrase_frame = ttk.LabelFrame(
            self, text="2. Phrases to find (one per line; may be left empty if only extracting metadata)")
        phrase_frame.pack(fill="x", **pad)
        self.phrase_box = tk.Text(phrase_frame, height=6, wrap="word")
        self.phrase_box.pack(fill="x", padx=6, pady=6)
        self.phrase_box.insert("1.0", "uncertainty\nsample size\nconfidence interval")

        opt_frame = ttk.LabelFrame(self, text="3. Options")
        opt_frame.pack(fill="x", **pad)
        self.trim_var = tk.BooleanVar(value=True)
        self.whole_var = tk.BooleanVar(value=False)
        self.meta_var = tk.BooleanVar(value=True)
        ttk.Checkbutton(
            opt_frame,
            text="Phrase search: exclude front matter, Introduction, and References",
            variable=self.trim_var).pack(anchor="w", padx=6, pady=2)
        ttk.Checkbutton(
            opt_frame, text="Phrase search: match whole words only",
            variable=self.whole_var).pack(anchor="w", padx=6, pady=2)
        ttk.Checkbutton(
            opt_frame, text="Extract authors, affiliations, and funding sources",
            variable=self.meta_var).pack(anchor="w", padx=6, pady=2)

        action_row = ttk.Frame(self)
        action_row.pack(fill="x", **pad)
        self.search_btn = ttk.Button(action_row, text="Run", command=self.start_search)
        self.search_btn.pack(side="left")
        self.save_btn = ttk.Button(action_row, text="Save report (.txt)...",
                                   command=self.save_results, state="disabled")
        self.save_btn.pack(side="left", padx=6)
        self.matches_btn = ttk.Button(action_row, text="Save phrase matches (.csv)...",
                                      command=self.save_matches_csv, state="disabled")
        self.matches_btn.pack(side="left")
        self.csv_btn = ttk.Button(action_row, text="Save authors/funding (.csv)...",
                                  command=self.save_meta_csv, state="disabled")
        self.csv_btn.pack(side="left", padx=6)

        self.status_var = tk.StringVar(value="Ready.")
        ttk.Label(self, textvariable=self.status_var).pack(anchor="w", padx=10)

        result_frame = ttk.LabelFrame(self, text="Results")
        result_frame.pack(fill="both", expand=True, **pad)
        self.result_box = tk.Text(result_frame, wrap="word", state="disabled")
        scroll = ttk.Scrollbar(result_frame, command=self.result_box.yview)
        self.result_box.configure(yscrollcommand=scroll.set)
        scroll.pack(side="right", fill="y")
        self.result_box.pack(fill="both", expand=True, padx=(6, 0), pady=6)

    # --- PDF list handling
    def add_pdfs(self):
        paths = filedialog.askopenfilenames(
            title="Select PDF file(s)", filetypes=[("PDF files", "*.pdf")])
        for p in paths:
            if p not in self.pdf_paths:
                self.pdf_paths.append(p)
                self.pdf_list.insert("end", p)

    def remove_selected(self):
        for idx in reversed(self.pdf_list.curselection()):
            self.pdf_list.delete(idx)
            del self.pdf_paths[idx]

    def clear_pdfs(self):
        self.pdf_list.delete(0, "end")
        self.pdf_paths.clear()

    # --- Running
    def start_search(self):
        phrases = [p.strip() for p in self.phrase_box.get("1.0", "end").splitlines()
                   if p.strip()]
        want_meta = self.meta_var.get()
        if not self.pdf_paths:
            messagebox.showwarning("No PDF", "Please add at least one PDF.")
            return
        if not phrases and not want_meta:
            messagebox.showwarning(
                "Nothing to do",
                "Enter at least one phrase or tick the authors/funding option.")
            return

        for b in (self.search_btn, self.save_btn, self.matches_btn, self.csv_btn):
            b.config(state="disabled")
        self.status_var.set("Working...")
        self._set_results("")

        args = (list(self.pdf_paths), phrases, self.whole_var.get(),
                self.trim_var.get(), want_meta)
        threading.Thread(target=self._worker, args=args, daemon=True).start()
        self.after(100, self._poll_queue)

    def _worker(self, pdf_paths, phrases, whole_word, trim, want_meta):
        header = (
            "PDF ANALYSIS REPORT\n"
            f"Generated: {datetime.now():%Y-%m-%d %H:%M:%S}\n"
            f"Phrases: {', '.join(phrases) if phrases else '(none)'}\n"
            f"Whole words only: {'yes' if whole_word else 'no'}\n"
            f"Sections excluded from phrase search: {'yes' if trim else 'no'}\n"
            f"Authors/affiliations/funding extracted: {'yes' if want_meta else 'no'}\n\n"
        )
        parts, meta_rows, match_rows = [header], [], []
        for path in pdf_paths:
            try:
                text, row, mrows = process_pdf(path, phrases, whole_word, trim, want_meta)
                parts.append(text)
                if row:
                    meta_rows.append(row)
                match_rows.extend(mrows)
            except Exception as exc:
                parts.append(f"FILE: {os.path.basename(path)}\nERROR: {exc}\n")
        self.result_queue.put(("\n".join(parts), meta_rows, match_rows))

    def _poll_queue(self):
        try:
            report, meta_rows, match_rows = self.result_queue.get_nowait()
        except queue.Empty:
            self.after(100, self._poll_queue)
            return
        self.report_text = report
        self.meta_rows = meta_rows
        self.match_rows = match_rows
        self._set_results(report)
        self.search_btn.config(state="normal")
        self.save_btn.config(state="normal")
        if match_rows:
            self.matches_btn.config(state="normal")
        if meta_rows:
            self.csv_btn.config(state="normal")
        self.status_var.set("Done.")

    def _set_results(self, text):
        self.result_box.config(state="normal")
        self.result_box.delete("1.0", "end")
        self.result_box.insert("1.0", text)
        self.result_box.config(state="disabled")

    # --- Saving
    def save_results(self):
        if not self.report_text:
            return
        default = "pdf_analysis_report.txt"
        if len(self.pdf_paths) == 1:
            default = os.path.splitext(os.path.basename(self.pdf_paths[0]))[0] + "_report.txt"
        path = filedialog.asksaveasfilename(
            title="Save report", defaultextension=".txt", initialfile=default,
            filetypes=[("Text files", "*.txt")])
        if path:
            with open(path, "w", encoding="utf-8") as f:
                f.write(self.report_text)
            self.status_var.set(f"Saved to {path}")

    def _save_csv(self, rows, fields, title, default_name):
        path = filedialog.asksaveasfilename(
            title=title, defaultextension=".csv", initialfile=default_name,
            filetypes=[("CSV files", "*.csv")])
        if path:
            with open(path, "w", newline="", encoding="utf-8-sig") as f:
                writer = csv.DictWriter(f, fieldnames=fields)
                writer.writeheader()
                writer.writerows(rows)
            self.status_var.set(f"Saved to {path}")

    def save_meta_csv(self):
        if self.meta_rows:
            self._save_csv(
                self.meta_rows,
                ["File", "Authors", "Affiliations", "Correspondence", "Funding"],
                "Save authors/affiliations/funding", "authors_affiliations_funding.csv")

    def save_matches_csv(self):
        if self.match_rows:
            self._save_csv(
                self.match_rows,
                ["File", "Phrase", "Page", "Section", "Before", "Match", "After"],
                "Save phrase matches", "phrase_matches.csv")


if __name__ == "__main__":
    App().mainloop()
