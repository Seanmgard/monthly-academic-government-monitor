"""Optional independent check using Python 3.9+ and its standard library.
Run python tests/check_workbook.py [output/Current] in the project folder.
Works with the full, shorter and data-only builds. No network or Excel needed.
"""
from collections import Counter
from datetime import date, timedelta
from hashlib import sha256
from math import isclose
from pathlib import Path
from xml.etree import ElementTree as ET
from zipfile import ZipFile
import csv
import posixpath
import re
import sys

root=Path(sys.argv[1] if len(sys.argv)>1 else "example/Current")
support=root/"Support"
book=root/"Monitor_Data.xlsx"
expected=Path(sys.argv[2]) if len(sys.argv)>2 else None
tabs={"PubMed":"tblPubMed","NIH":"tblNIH","NSF":"tblNSF","Contracts":"tblContracts",
      "US monthly":"tblUSMonthly","European grants":"tblEuropeanGrants","EU funding":"tblEUFunding"}
csv.field_size_limit(2000000)
def rows(path):
    with path.open(encoding="utf-8-sig",newline="") as fh:
        yield from csv.DictReader(fh)
def letters(n):
    name=""
    while n:
        n,r=divmod(n-1,26)
        name=chr(65+r)+name
    return name
def eq(x,y):
    return isclose(float(x),float(y),rel_tol=3e-15,abs_tol=1e-4)
def get_hash(path):
    h=sha256()
    with open(path,"rb") as f:
        for block in iter(lambda:f.read(1024*1024),b""):
            h.update(block)
    return h.hexdigest()
assert get_hash(book)==(support/"Workbook_SHA256.txt").read_text().split()[0]
grid={r["sheet"]:r for r in rows(support/"Workbook_tables.csv")}
meta=list(rows(support/"Workbook_fields.csv"))
assert list(grid)==list(tabs)
monthly={r["month"]:r for r in rows(support/"data"/"monthly.csv")}
nih={r["month"]:r for r in rows(support/"data"/"nih_monthly.csv")}
eu={r["month"]:r for r in rows(support/"data"/"europe_monthly.csv")}
health={(r["id"],r["month"]):r for r in rows(support/"data"/"health_monthly.csv")}
usmonths=[m for m in monthly if m>=grid["US monthly"]["first_period"]]
cut=(support/"build.txt").read_text().split("Excel history in months ")[1].splitlines()[0]
eumonths=list(eu) if cut=="all" else sorted(eu)[-int(cut):]
tot=Counter()
countries=set()
headline_countries=set()
ncell=0
epoch=date(1899,12,30)
date_cache={}
def observed(day):
    if day not in date_cache:
        date_cache[day]=(epoch+timedelta(days=int(day))).isoformat()
    return date_cache[day]

def audit_row(tab,row,keys):
    if tab=="EU funding":
        countries.add(row["country"])
        if row["national_headline"]=="TRUE":headline_countries.add(row["country"])
        key=tuple(row[f] for f in ("country","period","source","series","sector","detail","basis"))
        assert row["eligible"]!="TRUE" or row["amount"]!=""
    else:
        month=row["month"][:7]
        assert row["month"].endswith("-01")
        assert month in (eumonths if tab=="European grants" else usmonths)
        if tab=="PubMed":
            key=row["pmid"]
            tot["pubmed",month]+=int(row["in_panel"]=="TRUE")
        elif tab=="NIH":
            key=row["appl_id"]
            tot["awards",month]+=float(row["award_usd"])
            tot["notices",month]+=1
            tot["s10",month]+=int(row["activity"]=="S10")
        elif tab=="NSF":
            key=row["award_id"]
            tot["nsf",month]+=1
        elif tab=="Contracts":
            key=(row["award_key"],row["modification"],row["action_date"])
            tot["net_obligations",month]+=float(row["obligation_usd"])
            tot["actions",month]+=1
        elif tab=="US monthly":
            key=month
            for f,k in (("outlays","nih_net_outlays_usd"),("all_pubmed","pubmed_entries"),
                        ("nsf","nsf_awards"),("actions","contract_actions"),
                        ("net_obligations","contract_obligations_usd")):
                assert eq(monthly[month][f],row[k]),(f,month)
        else:
            src=row["source"]
            assert src in {"CORDIS","UKRI","ANR","Foerderkatalog"}
            assert bool(row["amount_gbp"])==(src=="UKRI") and bool(row["amount_eur"])!=(src=="UKRI")
            key=(src,row["project_id"],row["org_id"],row["reference"])
            tot[src,month]+=float(row["amount_gbp"] or row["amount_eur"])
    assert key and key not in keys,(tab,key)
    keys.add(key)

with ZipFile(book) as z:
    members=set(z.namelist())
    assert len(members)==len(z.namelist())
    assert not any(re.match(r"xl/(charts|drawings|externalLinks|pivot|vba)",p) for p in members)
    worksheets=[e.get("name") for e in ET.fromstring(z.read("xl/workbook.xml")).findall(".//{*}sheet")
                if e.get("state","visible")=="visible"]
    assert worksheets==list(tabs)
    assert len([p for p in members if re.fullmatch(r"xl/worksheets/sheet\d+.xml",p)])==7
    assert len([p for p in members if re.fullmatch(r"xl/tables/table\d+.xml",p)])==7
    for p in members:
        if p.endswith(".rels"):
            for rel in ET.fromstring(z.read(p)):
                target=posixpath.normpath(posixpath.join(posixpath.dirname(posixpath.dirname(p)),rel.get("Target"))).lstrip("/")
                assert rel.get("TargetMode")!="External" and target in members,(p,target)
        elif p.endswith(".xml") and not p.startswith("xl/worksheets/"):
            ET.fromstring(z.read(p))
    strings=["".join(it.itertext()) for it in ET.fromstring(z.read("xl/sharedStrings.xml"))]
    for i,(tab,tname) in enumerate(tabs.items(),1):
        g=grid[tab]
        fields=[r["field"] for r in meta if r["sheet"]==tab]
        types=[r["stored_as"] for r in meta if r["sheet"]==tab]
        n=int(g["rows"])
        assert g["table"]==tname and len(fields)==int(g["columns"])
        ref=f"A1:{letters(len(fields))}{max(2,n+1)}"
        colnum={letters(j+1):j for j in range(len(fields))}
        rels=ET.fromstring(z.read(f"xl/worksheets/_rels/sheet{i}.xml.rels"))
        files=[r.get("Target") for r in rels if r.get("Type").endswith("/table")]
        assert len(files)==1
        t=ET.fromstring(z.read("xl/tables/"+posixpath.basename(files[0])))
        assert t.get("name")==t.get("displayName")==tname
        assert t.get("ref")==t.find("{*}autoFilter").get("ref")==ref
        assert [el.get("name") for el in t.findall(".//{*}tableColumn")]==fields
        assert t.find("{*}tableStyleInfo").get("showRowStripes")=="1"
        expected_rows=rows(expected/(tname+".csv")) if expected else None
        keys=set()
        with z.open(f"xl/worksheets/sheet{i}.xml") as stream:
            k=0
            flags=set()
            for _,el in ET.iterparse(stream,events=("end",)):
                tag=el.tag.rsplit("}",1)[-1]
                if tag=="f":raise ValueError("Formula in data sheet")
                if tag=="pane":
                    assert el.get("state")=="frozen" and el.get("ySplit")=="1"
                    flags.add(tag)
                if tag=="dimension":
                    assert el.get("ref")==ref
                    flags.add(tag)
                if tag=="tablePart":flags.add(tag)
                if tag!="row":continue
                k+=1
                assert int(el.get("r"))==k
                if k==1:
                    assert [strings[int(c[0].text)] for c in el]==fields
                    el.clear()
                    continue
                if not n:
                    assert not len(el)
                    continue
                vals=[""]*len(fields)
                for c in el:
                    j=colnum[c.get("r").rstrip("0123456789")]
                    assert not vals[j]
                    typ=types[j]
                    assert c.get("t","n")=={"character":"inlineStr","logical":"b","number":"n","date":"n"}[typ]
                    v=c[0][0].text if typ=="character" else c[0].text
                    if typ=="date":v=observed(v)
                    if typ=="logical":v={"1":"TRUE","0":"FALSE"}[v]
                    if typ=="character" and "_x005F_" in v:v=re.sub(r"_x005F_([xX][0-9A-Fa-f]{4}_)",r"_\1",v)
                    vals[j]=v
                ncell+=len(el)
                row=dict(zip(fields,vals))
                audit_row(tab,row,keys)
                if expected:
                    src=next(expected_rows)
                    for j,(name,v) in enumerate(row.items()):
                        assert src[name]==v or (types[j]=="number" and v and src[name] and eq(v,src[name])),(tab,k,name,src[name],v)
                el.clear()
            assert k==max(2,n+1) and len(keys)==n and len(flags)==3,(tab,k,n,flags)
            if expected:assert next(expected_rows,None) is None
        print("PASS ",tab,n,tname,ref,flush=True)
    assert z.testzip() is None
assert len(countries)==27 and countries==headline_countries
for m in usmonths:
    for name in ("pubmed","awards","s10","actions","net_obligations","nsf"):
        assert eq(monthly[m][name],tot[name,m]),(m,name,monthly[m][name],tot[name,m])
    assert eq(nih[m]["notices"],tot["notices",m])
for m in eumonths:
    assert eq(float(eu[m]["eu_eur"])+float(eu[m]["rec_eur"]),tot["CORDIS",m])
    assert eq(eu[m]["uk_gbp"],tot["UKRI",m])
    for country,src in (("DE","Foerderkatalog"),("FR","ANR")):
        assert eq(health[country,m]["eur"],tot[src,m])
print(f"PASS  {ncell:,} populated cells, {len(usmonths)} US months, {len(eumonths)} European grant months, 27 countries")

