"""Fit per-mode nonnegative logistic weights and evaluate held-out introduction slates."""
import argparse
import csv
import datetime as dt
import json
import math
from collections import defaultdict


def instant(value):
    stamp = dt.datetime.fromisoformat(value.replace('Z', '+00:00'))
    if stamp.tzinfo is None:
        raise ValueError('timestamps must include UTC offset')
    return stamp


def features(row):
    return [min(int(row['genres']), 5) / 5, min(int(row['mutual']), 10) / 10]


def fit(rows):
    weights = [0., 0.]
    bias = 0.
    for _ in range(250):
        gradient = [0., 0.]
        residual = 0.
        for row in rows:
            x = features(row)
            z = bias + sum(a*b for a, b in zip(weights, x))
            error = int(row['outcome']) - 1 / (1 + math.exp(-z))
            residual += error
            for i in range(2):
                gradient[i] += error*x[i]
        bias += 0.25*residual/len(rows)
        weights = [max(0., min(10., w+0.25*(g/len(rows)-0.01*w)))
                   for w, g in zip(weights, gradient)]
    return weights


def evaluate(rows, weights):
    slates = defaultdict(list)
    for row in rows:
        slates[row['slate']].append(row)
    ranks = []
    for slate in slates.values():
        def order(row):
            learned = sum(a*b for a, b in zip(weights, features(row)))
            return (-int(row['fit']), -learned, -int(row['mutual']), int(row['tie_order']))
        ordered = sorted(slate, key=order)
        ranks.append(next((1/i for i, row in enumerate(ordered, 1) if row['outcome']=='1'), 0))
    return {'slates': len(ranks), 'mrr': sum(ranks)/len(ranks) if ranks else None}


def train(rows, cutoff, asof):
    result = {}
    for mode in ('artist', 'collaborator'):
        pool = [r for r in rows if r['mode']==mode]
        train_rows = [r for r in pool if instant(r['shown_at']) < cutoff and instant(r['label_ready_at']) < cutoff]
        test = [r for r in pool if cutoff <= instant(r['shown_at']) and instant(r['label_ready_at']) <= asof]
        if {r['outcome'] for r in train_rows} != {'0','1'} or not test:
            result[mode] = {'status': 'insufficient_data'}
            continue
        weights = fit(train_rows)
        metrics = {}
        for name, group in [('all', test), ('newcomer',[r for r in test if r['newcomer']=='1']),
                            ('niche',[r for r in test if r['niche']=='1'])]:
            metrics[name] = {'baseline': evaluate(group,[0,0]), 'model': evaluate(group,weights)}
        result[mode] = {'train_rows':len(train_rows),'weights':weights,'evaluation':metrics}
    return result


if __name__ == '__main__':
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('csv')
    parser.add_argument('--cutoff', required=True, type=instant)
    parser.add_argument('--asof', required=True, type=instant)
    args = parser.parse_args()
    if args.asof <= args.cutoff:
        parser.error('asof must follow cutoff')
    with open(args.csv, newline='') as source:
        rows = list(csv.DictReader(source))
    for row in rows:
        if instant(row['label_ready_at']) <= instant(row['shown_at']) or row['outcome'] not in ('0','1'):
            parser.error('label requires a complete outcome window')
    print(json.dumps(train(rows,args.cutoff,args.asof),indent=2))
