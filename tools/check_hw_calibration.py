"""Independent premium panels and a noisy weighted least-squares fit."""
import argparse
from math import exp, sin
from pathlib import Path
import subprocess

import numpy as np
from scipy.optimize import least_squares

from check_hw_swaption import direct


def schedules():
    specs=[]
    for i,(e,tenor) in enumerate([(1,3),(1,10),(2,4),(2,7),(3,5),(4,7),(5,3),(5,12),
                                 (1.5,6),(2.5,5),(3.5,8),(6,11)]):
        u=e+(0.25 if i%2==0 else 0.)
        pay=[u+j for j in range(1,tenor+1)]
        dfs=[exp(-.033*t) for t in pay]
        specs.append((e,u,pay,exp(-.033*u),dfs,100.,[2.9 if i%3==0 else 3.5]*len(pay),1 if i%2==0 else -1))
    return specs


def price(params,quote):
    return direct(*params,*quote)[0]


def run(exe,params,noisy=False,write=None):
    data=schedules()
    n=8
    shift=[.013*sin(i+1) if noisy and i<n else 0. for i in range(len(data))]
    scales=[.035+.005*(i%3) for i in range(len(data))]
    target=np.array([price(params,q)+b for q,b in zip(data,shift)])
    lines=[]
    for i,(e,u,pay,df0,df,nom,c,side) in enumerate(data):
        rows=[(e,u,df0,nom,side,len(pay),target[i],scales[i]),*zip(pay,df,c)]
        lines.extend(" ".join(map(str,row)) for row in rows)
    text=f"{n} {len(data)-n}\n"+"\n".join(lines)+"\n"
    p=subprocess.run([exe],input=text,text=True,capture_output=True,check=True)
    rows=[line.split(",") for line in p.stdout.splitlines()]
    head=rows[0]
    assert head[5:]==["2","F","0"],head
    fitted=np.array(head[1:3],float)
    if noisy:
        ref=least_squares(lambda x:(np.array([price(x,q) for q in data[:n]])-target[:n])/scales[:n],
                          params,bounds=([1e-5,1e-6],[3.,.3]),ftol=1e-11,xtol=1e-11,gtol=1e-11)
        assert ref.success
        err=max(abs(fitted-ref.x))
        assert err<1e-7 and abs(float(head[3])-np.sqrt(np.mean(ref.fun**2)))<1e-9
        print("Noisy price panel RMS",float(head[3]),"max parameter difference vs SciPy",err)
    else:
        assert max(abs(fitted-params))<1e-8
        assert len(rows)==5
        err=max(abs(float(row[-1])) for row in rows[1:])
        assert err<1e-8
        print("Clean panel parameters",fitted,"largest absolute held-out premium error",err)
    if write:
        write.write_text(text)


if __name__=="__main__":
    p=argparse.ArgumentParser()
    p.add_argument("--exe",required=True)
    p.add_argument("--write",type=Path)
    a=p.parse_args()
    run(a.exe,(.14,.025),write=a.write)
    run(a.exe,(.34,.018))
    run(a.exe,(.14,.025),noisy=True)
