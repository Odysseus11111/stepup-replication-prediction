"""Minimal reader for R .rds files (XDR serialization, versions 2 and 3).

Supports the object types found in data frames: atomic vectors, lists,
pairlists, symbols, attributes, factors, references, and common ALTREP
classes (compact sequences and wrappers).
"""
import gzip
import struct

import numpy as np
import pandas as pd

NA_INT = -2147483648


class RObject:
    def __init__(self, rtype, value, attrs=None):
        self.rtype = rtype
        self.value = value
        self.attrs = attrs or {}


class Reader:
    def __init__(self, data):
        self.d = data
        self.p = 0
        self.refs = []

    def int(self):
        v = struct.unpack_from(">i", self.d, self.p)[0]
        self.p += 4
        return v

    def length(self):
        n = self.int()
        if n == -1:
            hi, lo = self.int(), self.int()
            n = (hi << 32) + lo
        return n

    def attrs_from_pairlist(self, pl):
        out = {}
        if pl is None:
            return out
        for tag, val in pl.value:
            out[tag] = val
        return out

    def item(self):
        flags = self.int()
        t = flags & 0xFF
        has_attr = bool(flags & (1 << 9))
        has_tag = bool(flags & (1 << 10))

        if t == 254:            # NILVALUE
            return None
        if t in (253, 252, 251, 250, 242, 241):
            return RObject("special", t)
        if t == 255:            # REFSXP
            idx = flags >> 8
            if idx == 0:
                idx = self.int()
            return self.refs[idx - 1]
        if t == 1:              # SYMSXP
            name = self.item()
            sym = name.value if isinstance(name, RObject) else name
            self.refs.append(sym)
            return sym
        if t == 9:              # CHARSXP
            n = self.int()
            if n == -1:
                return None
            s = self.d[self.p:self.p + n].decode("utf-8", errors="replace")
            self.p += n
            return s
        if t in (2, 6, 239, 240):   # LISTSXP, LANGSXP, ATTRLISTSXP, ATTRLANGSXP
            items = []
            attrs = None
            while True:
                if has_attr:
                    attrs = self.item()
                tag = self.item() if has_tag else None
                car = self.item()
                items.append((tag, car))
                nxt = self.int()
                nt = nxt & 0xFF
                if nt == 254:
                    break
                if nt not in (2, 6, 239, 240):
                    self.p -= 4
                    items.append((None, self.item()))
                    break
                has_attr = bool(nxt & (1 << 9))
                has_tag = bool(nxt & (1 << 10))
            return RObject("pairlist", items, self.attrs_from_pairlist(attrs))
        if t in (10, 13):       # LGLSXP, INTSXP
            n = self.length()
            v = np.frombuffer(self.d, dtype=">i4", count=n, offset=self.p).astype(np.int64)
            self.p += 4 * n
            obj = RObject("lgl" if t == 10 else "int", v)
        elif t == 14:           # REALSXP
            n = self.length()
            v = np.frombuffer(self.d, dtype=">f8", count=n, offset=self.p).astype(np.float64)
            self.p += 8 * n
            obj = RObject("real", v)
        elif t == 16:           # STRSXP
            n = self.length()
            obj = RObject("str", [self.item() for _ in range(n)])
        elif t in (19, 20):     # VECSXP, EXPRSXP
            n = self.length()
            obj = RObject("list", [self.item() for _ in range(n)])
        elif t == 238:          # ALTREP_SXP
            info = self.item()
            state = self.item()
            attr = self.item()
            cls = info.value[0][1] if isinstance(info, RObject) else None
            obj = self.altrep(cls, state)
            obj.attrs = self.attrs_from_pairlist(attr)
            return obj
        else:
            raise ValueError(f"Unsupported SEXP type {t} at byte {self.p}")
        if has_attr:
            obj.attrs = self.attrs_from_pairlist(self.item())
        return obj

    def altrep(self, cls, state):
        if cls in ("compact_intseq", "compact_realseq"):
            n, start, inc = state.value[:3]
            v = start + inc * np.arange(int(n))
            return RObject("int" if cls == "compact_intseq" else "real", v)
        if cls and cls.startswith("wrap_"):
            return state.value[0]
        if cls == "deferred_string":
            arg = state.value[0][1] if state.rtype == "pairlist" else state.value[0]
            return RObject("str", [str(x) for x in arg.value])
        if isinstance(state, RObject):
            return state
        raise ValueError(f"Unsupported ALTREP class {cls}")


def read_rds(path):
    data = gzip.open(path).read()
    if data[:2] != b"X\n":
        raise ValueError("Only XDR-format .rds files are supported")
    r = Reader(data)
    r.p = 2
    version = r.int()
    r.int()
    r.int()
    if version == 3:
        n = r.int()
        r.p += n
    return r.item()


def to_python(obj):
    """Convert an atomic RObject to a numpy array or pandas Categorical."""
    if obj is None:
        return None
    if obj.rtype == "lgl":
        v = obj.value
        out = np.where(v == NA_INT, np.nan, v.astype(float))
        if not np.isnan(out).any():
            return out.astype(bool)
        return out
    if obj.rtype == "int":
        v = obj.value
        levels = obj.attrs.get("levels")
        if levels is not None:
            labels = np.array(levels.value, dtype=object)
            codes = np.where(v == NA_INT, -1, v - 1)
            return pd.Categorical.from_codes(codes, categories=labels)
        if (v == NA_INT).any():
            return np.where(v == NA_INT, np.nan, v.astype(float))
        return v
    if obj.rtype == "real":
        return obj.value
    if obj.rtype == "str":
        return np.array(obj.value, dtype=object)
    raise ValueError(f"Cannot convert {obj.rtype}")


def read_rds_dataframe(path, columns=None):
    obj = read_rds(path)
    names = obj.attrs["names"].value
    cols = {}
    for name, col in zip(names, obj.value):
        if columns is None or name in columns:
            cols[name] = to_python(col)
    return pd.DataFrame(cols)
