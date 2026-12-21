from support import HERE, ROOT, Path, build, json, subprocess, sys, tempfile
from openapi_spec_validator import validate
import jsonschema
import copy

sys.path.insert(0, str(ROOT / "tools/backend"))
from openapi import render, pairs


def test():
    src = ROOT / "examples/backend"
    config = json.loads((src / "service.json").read_text(), object_pairs_hook=pairs)
    artifacts = render(config)
    assert artifacts == render(config)
    for name, data in artifacts.items():
        assert (src / "generated" / name).read_text() == data
    for kind in ("unknown", "overlap", "missing"):
        bad = copy.deepcopy(config)
        if kind == "unknown":
            bad["models"]["Stop"]["kind"]["type"] = "custom"
        elif kind == "overlap":
            bad["routes"].append(dict(bad["routes"][0], id="other", path="/items/1"))
        else:
            del bad["models"]["Stop"]
        try:
            render(bad)
        except (ValueError, KeyError):
            pass
        else:
            raise AssertionError(kind)
    doc = json.loads(artifacts["openapi.json"])
    validate(doc)
    schema = doc["paths"]["/items/{id}"]["post"]["requestBody"]["content"]["application/json"]["schema"]
    validator = jsonschema.Draft202012Validator(dict(schema, components=doc["components"]),
                                               format_checker=jsonschema.FormatChecker())
    create = {"kind": "create", "when": "2025-05-02T01:02:03.123456789Z", "price": "-123.40"}
    values = [(create, True), (dict(create, note=None), True), (dict(create, note="test"), True),
              (dict(create, price=0), False), (dict(create, price="01"), False),
              (dict(create, price=None), False), (dict(create, when="bad"), False),
              (dict(create, note=4), False), ({"kind": "stop"}, True), ({"kind": "x"}, False),
              (dict(create, unknown=4), False), ({}, False)]
    with tempfile.TemporaryDirectory() as d:
        exe = Path(d) / "contract"
        build(HERE / "Contract.hs", exe, options=["-i" + str(src / "generated"), "--recursion-limit=512"])
        for payload, expected in values:
            assert validator.is_valid(payload) == expected, payload
            status = subprocess.check_output([exe, json.dumps(payload)], timeout=5)
            assert (int(status) == 200) == expected, (payload, status)
    print("OpenAPI and compiled codecs agree on", len(values), "cases")


if __name__ == "__main__":
    test()
