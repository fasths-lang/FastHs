"""Generate one typed row module from a v1 PostgreSQL catalog snapshot."""
import argparse
import hashlib
import json
import re
from pathlib import Path


def unique(items):
    result = {}
    for key, value in items:
        if key in result:
            raise ValueError(f"duplicate snapshot key {key}")
        result[key] = value
    return result


def ident(name):
    if not re.fullmatch(r"[A-Za-z_][A-Za-z_0-9]*", name):
        raise ValueError(f"explicit identifier mapping required for {name!r}")
    return name[0].upper() + name[1:]


def codec(col, extra):
    name, typ = ident(col["name"]), col["type"]
    if col["enum"] is not None:
        labels = col["enum"]
        if not isinstance(labels, list) or not isinstance(typ, str) or not typ:
            raise ValueError(f"invalid enum for {name}")
        values = ["V" + name + "_" + ident(s) for s in labels]
        if not values or len(set(values)) != len(values):
            raise ValueError(f"enum collision for {name}")
        extra.append("data E" + name + " = " + " | ".join(values) + " deriving (Eq)")
        for value, label in zip(values, labels):
            extra.append(f'parse{name} "{label}" = Just {value}')
        extra.append(f"parse{name} _ = Nothing")
        for value, label in zip(values, labels):
            extra.append(f'emit{name} {value} = "{label}"')
        return "E" + name, "parse" + name, "emit" + name
    if typ == "text":
        return "String", "C.text", "id"
    if typ == "date":
        return "K.Date", "C.date", "K.formatDate"
    if typ == "uuid":
        return "C.Uuid", "C.uuid", "C.uuidText"
    if typ in ("bigint", "integer", "smallint"):
        bits = {"bigint": 64, "integer": 32, "smallint": 16}[typ]
        bound = 2**(bits - 1)
        lo = "minBound" if bits == 64 else f"(-{bound})"
        return "Int", f"(C.integer {lo} {bound-1})", "show"
    if m := re.fullmatch(r"numeric\(([0-9]+),([0-9]+)\)", typ):
        p, s = map(int, m.groups())
        if not 0 <= s <= p <= 76 or p == 0:
            raise ValueError(f"unsupported precision {typ}")
        extra.append(f"data Scale{name} = Unit{name}")
        return f"D.Value Scale{name}", f"(C.numeric {p} {s})", "D.render"
    if m := re.fullmatch(r"timestamp(?:\(([0-6])\))? (with|without) time zone", typ):
        precision = m[1] or "6"
        if m[2] == "with":
            return "T.Instant", f"(C.timestamp {precision})", "C.timeText"
        return "C.Civil", f"(C.civil {precision})", "C.civilText"
    raise ValueError(f"explicit codec required for {typ}")


def generate(model):
    if type(model["version"]) != int or model["version"] != 1 or set(model) != {"schema", "table", "version", "columns"}:
        raise ValueError("expected v1 base table snapshot")
    schema, table = ident(model["schema"]), ident(model["table"])
    if not table[0].isupper():
        raise ValueError("explicit table name required")
    fields, extra, readers, params, args, names = [], [], [], [], [], set()
    if not 1 <= len(model["columns"]) <= 128:
        raise ValueError("expected 1..128 columns")
    for i, col in enumerate(model["columns"]):
        if set(col) != {"name", "type", "nullable", "enum"} or type(col["nullable"]) is not bool:
            raise ValueError("column needs type, nullability and enum metadata")
        name = ident(col["name"])
        if name in names:
            raise ValueError(f"duplicate generated column {name}")
        names.add(name)
        ty, read, write = codec(col, extra)
        opt = col["nullable"]
        field = "col" + name
        fields.append(field + " :: " + (f"Maybe ({ty})" if opt else ty))
        fn = "optional" if opt else "field"
        kind = "enum" if col["enum"] is not None else col["type"]
        readers.append(f'  v{i} <- C.{fn} "{col["name"]} expected {kind}" {read} c{i}')
        args.append(f"v{i}")
        value = f"({field} r)"
        params.append(f"fmap {write} {value}" if opt else f"Just ({write} {value})")
    digest = hashlib.sha256(json.dumps(model, sort_keys=True).encode()).hexdigest()
    pattern = ", ".join(f"c{i}" for i in range(len(args)))
    return "\n".join([
        f"-- Catalog SHA-256 {digest}",
        f"-- Generated for {schema}.{table} in declared column order. Regenerate on DDL changes.",
        f"module {table}Row where", "import qualified Database.PostgreSQL.Codec as C",
        "import qualified Data.Decimal.Scaled as D", "import qualified Data.Time.Zoned as T", "",
        "import qualified Data.Time.Calendar as K", "",
        *extra, "data Row = Row { " + ", ".join(fields) + " } deriving (Eq)", "",
        "decode :: [Maybe String] -> Either String Row",
        f"decode [{pattern}] = do",
        *readers, "  return (Row " + " ".join(args) + ")", 'decode _ = Left "column count"', "",
        "params :: Row -> Either String [Maybe String]",
        "params r = do", "  let xs = [" + ", ".join(params) + "]",
        "  _ <- decode xs", "  return xs", ""])


if __name__ == "__main__":
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("snapshot", type=Path)
    p.add_argument("output", type=Path)
    p.add_argument("--check", action="store_true")
    args = p.parse_args()
    try:
        text = generate(json.loads(args.snapshot.read_text(), object_pairs_hook=unique))
    except (KeyError, ValueError, TypeError) as error:
        p.error(str(error))
    if args.check:
        if not args.output.is_file() or args.output.read_text() != text:
            p.error(f"stale module {args.output}")
    else:
        args.output.write_text(text)
