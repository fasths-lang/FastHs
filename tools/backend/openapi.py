"""Emit FastHs route tables and OpenAPI 3.1 from one explicit JSON description."""
import argparse
import json
from pathlib import Path
import re

TYPES = {
    "text": ("Text", {"type": "string"}),
    "number": ("Number", {"type": "number"}),
    "boolean": ("Boolean", {"type": "boolean"}),
    "decimal": ("DecimalText", {"type": "string", "pattern": r"^-?(0|[1-9][0-9]*)(\.[0-9]+)?$"}),
    "instant": ("UtcNanos", {"type": "string", "format": "date-time",
                            "pattern": r"^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}:[0-9]{2}\.[0-9]{9}Z$"}),
}


def pairs(items):
    out = {}
    for key, value in items:
        if key in out:
            raise ValueError(f"duplicate descriptor {key}")
        out[key] = value
    return out


def names(items):
    if not isinstance(items, list) or not all(isinstance(i, str) and re.fullmatch("[a-zA-Z_][a-zA-Z_0-9-]*", i)
                                              for i in items) or len(set(items)) != len(items):
        raise ValueError(f"invalid or duplicate names {items}")
    return items


def array(items):
    return "[" + ",".join(items) + "]"


def record(fields):
    if len(fields) > 128:
        raise ValueError("too many record fields")
    strings, props, required = [], {}, []
    for key in names(sorted(fields)):
        f = fields[key]
        if set(f) - {"type", "optional", "nullable"}:
            raise ValueError(f"unsupported field metadata {key}")
        typ = f["type"]
        if isinstance(typ, list) and typ:
            codec, schema = "(R.Choice " + json.dumps(names(typ)) + ")", {"type": "string", "enum": typ}
        elif isinstance(typ, str) and typ in TYPES:
            suffix, schema = TYPES[typ]
            codec = "R." + suffix
        else:
            raise ValueError(f"unsupported field type {typ}")
        optional, nullable = f.get("optional", False), f.get("nullable", False)
        if type(optional) is not bool or type(nullable) is not bool:
            raise ValueError(f"invalid presence flags {key}")
        if not optional:
            required.append(key)
        props[key] = {"anyOf": [schema, {"type": "null"}]} if nullable else schema
        strings.append(f'R.Field "{key}" {codec} {not optional} {nullable}')
    return array(strings), {"type": "object", "properties": props, "required": required,
                            "additionalProperties": False}


def render(config):
    hs = ["module Routes (routes) where", "", "import qualified Network.HTTP.Route as R", "",
          "routes :: [R.Spec]"]
    names(list(config["models"]))
    models = {key: record(spec) for key, spec in sorted(config["models"].items())}
    paths, entries, patterns, operations = {}, [], [], set()

    def ref(name):
        return {"$ref": "#/components/schemas/" + name}

    def content(schema):
        return {"content": {"application/json": {"schema": schema}}}

    if len(config["routes"]) > 256:
        raise ValueError("too many routes")
    for r in sorted(config["routes"], key=lambda x: (x["path"], x["method"])):
        if set(r) != {"id", "path", "method", "query", "headers", "limit", "body", "responses"}:
            raise ValueError("missing or unsupported route metadata")
        ident, path, method = r["id"], r["path"], r["method"]
        limit, body, responses = r["limit"], names(r["body"]), r["responses"]
        if type(limit) is not int or not 0 < limit <= 16777216 or not body or not responses:
            raise ValueError("missing route codec or invalid size")
        if method not in ("POST", "PUT", "PATCH", "DELETE") or not re.fullmatch(
                r"(/([a-zA-Z0-9._-]+|\{[a-zA-Z_][a-zA-Z0-9_]*\}))+", path):
            raise ValueError(f"unsupported endpoint {method} {path}")
        parts = path.split("/")
        for m, other in patterns:
            if m == method and len(parts) == len(other) and all(
                    a == b or a.startswith("{") or b.startswith("{") for a, b in zip(parts, other)):
                raise ValueError(f"overlapping routes {method} {path}")
        names([ident])
        if ident in operations:
            raise ValueError(f"duplicate operation {ident}")
        operations.add(ident)
        patterns.append((method, parts))
        query, headers = names(r["query"]), names(r["headers"])
        names([v.lower() for v in headers])
        captures = names(re.findall(r"\{([^}]+)\}", path))
        params = [{"in": kind, "name": name, "required": True, "schema": {"type": "string"}}
                  for kind, keys in [("path", captures), ("query", query), ("header", headers)]
                  for name in keys]
        err = {"type": "object", "properties": {"error": {"type": "integer"}}, "required": ["error"]}
        output = {"default": {"description": "Rejected", **content(err)}}
        reply = []
        for code, name in sorted(responses.items()):
            if not re.fullmatch("[2-5][0-9]{2}", code):
                raise ValueError(f"invalid response status {code}")
            output[code] = {"description": name, **content(ref(name))}
            reply.append(f"({code},{models[name][0]})")
        operation = {"operationId": ident, "parameters": params, "responses": output,
                     "x-max-body-bytes": limit,
                     "requestBody": {"required": True, **content({"oneOf": [ref(s) for s in body]})}}
        paths.setdefault(path, {})[method.lower()] = operation
        entries.append(f'R.Spec "{ident}" "{method}" "{path}" {limit} {json.dumps(query)} '
                       f'{json.dumps(headers)} {array(models[s][0] for s in body)} {array(reply)}')
    doc = {"openapi": "3.1.0", "info": {"title": config["title"], "version": config["version"]},
           "components": {"schemas": {k: v for k, (_, v) in models.items()}}, "paths": paths}
    hs.append("routes =\n  [ " + "\n  , ".join(entries) + "\n  ]")
    return {"Routes.hs": "\n".join(hs) + "\n", "openapi.json": json.dumps(doc, indent=2, sort_keys=True) + "\n"}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("source", type=Path)
    parser.add_argument("directory", type=Path)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    try:
        artifacts = render(json.loads(args.source.read_text(), object_pairs_hook=pairs))
    except (KeyError, TypeError, ValueError) as e:
        parser.error(f"invalid service description {e}")
    for name, text in artifacts.items():
        path = args.directory / name
        if args.check:
            if not path.exists() or path.read_text() != text:
                parser.error(f"stale generated file {path}")
        else:
            path.parent.mkdir(parents=True, exist_ok=True)
            path.write_text(text)


if __name__ == "__main__":
    main()
