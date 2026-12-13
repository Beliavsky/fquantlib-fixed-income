"""Standalone Decimal check of the CME IMM-strip inputs with our scenario assumptions."""
from decimal import Decimal as D, getcontext

getcontext().prec = 45
prices = list(map(D, "95.895 96.290 96.605 96.815 96.940 96.985 96.965 96.910".split()))
contracts = [-100, -99, -99, -98, -97, -96, -95, -95]
tau = D(91) / 360
notional = D(100_000_000)


def discounts(shock):
    df = D(1)
    out = []
    for q, bump in zip(prices, shock, strict=True):
        rate = (100 - q) / 100 + D(bump) / 10_000
        df /= 1 + tau * rate
        out.append(df)
    return out


baseline = discounts([0] * 8)
coupon = (1 - baseline[-1]) / (tau * sum(baseline))
assert abs(coupon - D(".033303772940857033")) < D("1e-15")
print(f"Par fixed coupon: {100 * coupon:.12f}%")
scenarios = [
    ("Rates -1 bp", [-1] * 8),
    ("Rates -100 bp", [-100] * 8),
    ("Rates +100 bp", [100] * 8),
    ("Front -25, back +25", [-25] * 4 + [25] * 4),
    ("Front +25, back -25", [25] * 4 + [-25] * 4),
]
scenarios += [(f"Bucket {i + 1} -1 bp", [-int(i == j) for j in range(8)]) for i in range(8)]
for label, shock in scenarios:
    df = discounts(shock)
    swap = notional * (coupon * tau * sum(df) - (1 - df[-1]))
    future = -25 * sum(n * b for n, b in zip(contracts, shock, strict=True))
    print(f"{label:22s} {swap:16.2f} {future:16.2f} {swap + future:16.2f}")
