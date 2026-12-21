"""Compare size guards on two pinned suites. Record legacy divergences explicitly."""
from argparse import ArgumentParser
from pathlib import Path
import json
import sys

sys.path.insert(0,str(Path(__file__).resolve().parents[1]))
import whole_program as wp


def run(frozen,guarded,out):
    reports={}
    for mode,(path,pin) in (("frozen",frozen),("guarded",guarded)):
        d=Path(path)
        checked=wp.verify(d,pin)
        wp.require(checked["mode"]==mode,"wrong suite mode")
        reports[mode]=checked
    wp.require(not out.exists(),"output already exists")
    samples=[]
    ok=True
    for args in [(0,-1),(8,0),(11,0)]:
        c=wp.rattle_spec.case(args)
        for level in wp.LEVELS:
            for mode,(path,pin) in (("frozen",frozen),("guarded",guarded)):
                observation=wp.execute(Path(path)/level,c,120000,2)
                errors=wp.compare(c["expected"],observation)
                samples.append(dict(mode=mode,level=level,contract=c,observed=observation,mismatches=errors))
                if mode=="guarded" and errors:
                    ok=False
    result=dict(reports=reports,samples=samples,guarded_matched=ok)
    pin=wp.save(out,result)
    print(json.dumps(dict(sha256=pin,guarded_matched=ok,
                          legacy_mismatches=sum(1 for row in samples if row["mode"]=="frozen" and row["mismatches"]))))
    wp.require(ok,"guarded program differs")


if __name__=="__main__":
    p=ArgumentParser(description=__doc__)
    p.add_argument("--frozen",nargs=2,required=True,metavar=("DIR","PIN"))
    p.add_argument("--guarded",nargs=2,required=True,metavar=("DIR","PIN"))
    p.add_argument("--out",type=Path,required=True)
    run(**vars(p.parse_args()))
