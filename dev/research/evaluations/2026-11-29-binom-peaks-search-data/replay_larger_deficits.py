#!/usr/bin/env python3
"""Certify integer profiles of the shapes surviving the primitive screens."""
import argparse
import json
from pathlib import Path
import subprocess
from time import perf_counter


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('binary')
    parser.add_argument('shapes',type=Path)
    parser.add_argument('output',type=Path)
    args = parser.parse_args()
    args.output.mkdir(parents=True,exist_ok=True)
    for row in json.loads(args.shapes.read_text()):
        n = row['n']
        for i,parts in enumerate(row['remaining']):
            output = args.output/f'{n:03d}-{i:04d}.json'
            if output.exists():
                continue
            start = perf_counter()
            sample = ''.join(f'{y} {c}\n' for y,c in parts)
            result = subprocess.run([args.binary,'remaining-shape',str(n),'2500'],
                                    input=sample,stdout=subprocess.PIPE,
                                    check=True,text=True)
            lines = [line.split('\t') for line in result.stdout.splitlines()]
            verdict = [line for line in lines if line[0]=='summary']
            assert len(verdict)==1
            summary = dict(zip(('n','cap','shifts','v0','v1','v2','v3','profiles',
                                'evaluations','ties','unresolved','bimodal'),
                               map(int,verdict[0][1:])))
            out = dict(n=n,deficits=parts,summary=summary,rows=lines,
                       seconds=perf_counter()-start)
            temp = output.with_suffix('.tmp')
            temp.write_text(json.dumps(out,indent=2)+'\n')
            temp.replace(output)
            print(n,i,summary,flush=True)


if __name__ == '__main__':
    main()
