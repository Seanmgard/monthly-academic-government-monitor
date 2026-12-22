"""Independent checks for a full build. Only the Python standard library is needed."""
from collections import Counter, defaultdict
from pathlib import Path
from io import BytesIO
from zipfile import ZipFile
from xml.etree import ElementTree as ET
import csv, gzip, math, posixpath, re, sys
root=Path(sys.argv[1] if len(sys.argv)>1 else "example/Current")
data=root/"Support"/"data"
note=root/"Note"
ex=note/"Exhibits"
csv.field_size_limit(2_000_000)
def get(name,folder=data):
    file=folder/(name+".csv")
    op=open
    if not file.exists():
        file=folder/(name+".csv.gz")
        op=gzip.open
    with op(file,"rt",encoding="utf-8-sig",newline="") as stream:
        yield from csv.DictReader(stream)
def eq(x,y):
    assert math.isclose(float(x),float(y),rel_tol=1e-10,abs_tol=1e-7),(x,y)
def truth(x):
    return x in {"TRUE","True","1"}
months=[r["month"] for r in get("monthly")]
assert months==sorted(set(months)) and len(months)==38
ends=[months[-24:-12],months[-12:],months[-15:-12],months[-3:]]
papers={r["pmid"]:r["month"] for r in get("papers") if truth(r["in_panel"])}
hits=defaultdict(set)
for r in get("pubmed_hits"):
    if r["pmid"] in papers:hits[r["ID"]].add(r["pmid"])
for r in get("PubMed_counts",ex):
    for field,dates in zip(["prior","latest","prior3","latest3"],ends):
        assert int(r[field])==sum(papers[k] in dates for k in hits[r["ID"]]),(field,r["ID"])
print("PASS  PubMed annual and quarterly counts from distinct PMIDs and entry dates")
rules={r["code"]:r["owner"] for r in get("nih_mention_rules")}
universe={}
ids=defaultdict(dict)
eligible=Counter();available=Counter()
for r in get("nih_notices"):
    if r["reason"]!="In scope":continue
    y=r["fy"];eligible[y]+=1;available[y]+=truth(r["abstract_available"])
    if not r["mention_ids"]:continue
    k=r["appl_id"]
    for code in r["mention_ids"].split("|"):
        assert code in rules and (code,k) not in universe
        v=(r["month"],float(r["amount"]))
        universe[code,k]=v;ids[code][k]=v
        if rules[code]:ids[rules[code]][k]=v
for r in get("nih_text_coverage"):
    assert eligible[r["fy"]]==int(r["notices"]) and available[r["fy"]]==int(r["with_abstract"])
for r in get("nih_matches"):
    assert universe.pop((r["code"],r["appl_id"]))==(r["month"],float(r["amount"]))
assert not universe
for r in get("NIH_grant_mentions",ex):
    dollars=[amt for m,amt in ids[r["code"]].values() if r["from"]<=m<=r["through"]]
    assert len(dollars)==int(r["awards"])
    eq(sum(dollars),r["dollars"])
print("PASS  Keyword, product and deduplicated issuer grant counts and dollars")
series=defaultdict(list)
for r in get("Chart_series",ex): series[int(r["slide"])].append(r)
ppt=next(note.glob("*Monitor_*.pptx"))
pdf=ppt.with_suffix(".pdf")
assert pdf.stat().st_size>30000 and pdf.read_bytes().startswith(b"%PDF")
copy=list(get("Slide_text",note));assert len(copy)==60 and len({r["issue"] for r in copy})==1
titles=[r["heading"] for r in copy if r["field"]=="headline"]
assert len(titles)==12
with ZipFile(ppt) as z:
    assert z.testzip() is None
    members=set(z.namelist())
    for f in members:
        if not f.endswith((".xml",".rels")):continue
        part=ET.fromstring(z.read(f))
        if not f.endswith(".rels"):continue
        for relationship in part:
            loc=relationship.get("Target")
            if relationship.get("TargetMode")=="External":
                assert loc.startswith("https://")
            else:
                target=posixpath.normpath(posixpath.join(posixpath.dirname(posixpath.dirname(f)),loc)).lstrip("/")
                assert target in members,(f,target)
    charts=0
    for i in range(1,13):
        page=ET.fromstring(z.read("ppt/slides/slide%d.xml"%i))
        assert titles[i-1] in "".join(page.itertext())
        assert len(page.findall(".//{*}tbl"))==1
        assert len(page.findall(".//{*}chart"))==int(i in series)
        if i not in series:continue
        charts+=1
        src=series[i]
        c=ET.fromstring(z.read("ppt/charts/chart%d.xml"%charts))
        cs=c.findall(".//{*}ser")
        assert len(cs)==2
        div=100 if "%" in c.find(".//{*}valAx/{*}numFmt").get("formatCode") else 1
        for j,one in enumerate(cs,1):
            cat=[v.text for v in one.findall(".//{*}cat//{*}pt/{*}v")]
            values=[v.text for v in one.findall(".//{*}val//{*}pt/{*}v")]
            assert [r["group"] for r in src]==cat and len(values)==len(src)
            for r,v in zip(src,values):eq(float(r["value_%s"%j])/div,v)
        with ZipFile(BytesIO(z.read("ppt/embeddings/Series%d.xlsx"%charts))) as x:
            assert x.testzip() is None
            table=ET.fromstring(x.read("xl/worksheets/sheet1.xml"))
            rows=table.findall(".//{*}row")[1:]
            assert len(rows)==len(src)
            for entry,ref in zip(rows,src):
                for j in range(1,3):
                    eq(entry[j].find("{*}v").text,float(ref["value_%s"%j])/div)
print("PASS  12 native tables, %d editable charts, embedded Excel data, source relationships and slide titles"%charts)
