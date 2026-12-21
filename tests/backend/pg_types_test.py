"""Check generated schema drift and use a temporary Unix-only PostgreSQL cluster."""
import copy
import json
import sys
from support import ROOT, HERE, Path, build, postgres_path, service, subprocess, tempfile

GENERATED = ROOT / "examples/backend/generated"
TOOL = ROOT / "tools/backend/pg_types.py"


def test():
    pg = postgres_path()
    with tempfile.TemporaryDirectory(prefix="fhs-codec-") as directory:
        tmp = Path(directory)
        data = tmp / "pg"
        exe = tmp / "test"
        schema = tmp / "snapshot.json"
        golden = json.loads((GENERATED / "sample.json").read_text())

        def verify(model, valid):
            schema.write_text(json.dumps(model))
            p = subprocess.run([sys.executable, "-B", TOOL, schema, GENERATED / "SampleRow.hs",
                                "--check"], capture_output=True, text=True)
            assert p.returncode == (0 if valid else 2), p.stderr

        verify(golden, True)
        schema.write_text('{"version":0,' + json.dumps(golden)[1:])
        duplicate = subprocess.run([sys.executable, "-B", TOOL, schema, GENERATED / "SampleRow.hs",
                                    "--check"], capture_output=True, text=True)
        assert duplicate.returncode == 2 and "duplicate snapshot key version" in duplicate.stderr
        for index, changes in [(2, dict(nullable=None)), (0, dict(nullable=True)),
                               (3, dict(type="numeric(37,12)")), (2, dict(type="bigint")),
                               (2, dict(name="Id")), (2, dict(type="jsonb")),
                               (1, dict(enum=["buy", "Buy"]))]:
            altered = copy.deepcopy(golden)
            altered["columns"][index].update(changes)
            verify(altered, False)
        subprocess.run([pg / "initdb", "-D", data, "-U", "tester", "--auth-local=trust",
                        "--auth-host=reject", "--no-locale", "--no-sync"], check=True,
                       cwd=tmp, stdout=subprocess.DEVNULL)
        with service([pg / "postgres", "-D", data, "-h", "", "-k", tmp, "-p", "5432"], tmp,
                     lambda: (tmp / ".s.PGSQL.5432").exists()):
            client = ["psql", "-XqAt", "-v", "ON_ERROR_STOP=1", "-h", tmp, "-p", "5432",
                      "-U", "tester", "postgres"]
            ddl = """create type side as enum ('buy','sell');
            create table sample(id uuid not null,type side not null,qty integer not null,
              price numeric(38,12) not null,ts timestamptz not null,civil timestamp(3) not null,
              day date not null,note text)"""
            subprocess.run([*client, "-c", ddl], check=True)
            output = subprocess.check_output([*client, "-v", "schema=public", "-v", "table=sample",
                                              "-f", TOOL.with_name("catalog.sql")])
            assert json.loads(output) == golden
            for level in ("-O0", "-O2"):
                build(HERE / "PgCodecTest.hs", exe, ["postgres.c"], ["-l:libpq.so.5"], level,
                      options=["-i" + str(GENERATED), "--recursion-limit=1024"])
                info = (f"host={tmp} port=5432 user=tester dbname=postgres connect_timeout=2 "
                        "options='-c timezone=UTC -c datestyle=ISO'")
                subprocess.run([exe, info], cwd=tmp, check=True, timeout=15)
                print(level, "catalog, nullable PostgreSQL codecs and drift OK", flush=True)


if __name__ == "__main__":
    test()
