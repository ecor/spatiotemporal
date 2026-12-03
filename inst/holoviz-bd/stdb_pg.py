"""
stdb_pg.py -- Python access layer to a `spatiotemporal` PostgreSQL / PostGIS /
TimescaleDB database (schema of inst/docker/initdb/20_schema.sql).

It offers the same interface as `inst/holoviz/stdb.py` (SpatioTemporalDB), but
the time series are NOT loaded in memory: the small tables (p, variable,
provider, attribute, ...) are read once, while `get_ts()` sends a query to the
database for the selected stations, variables and period only.

Connection parameters, in order of priority:

1. the `.env` file of inst/docker/docker-compose.yml (POSTGRES_DB,
   POSTGRES_USER, POSTGRES_PASSWORD, STDB_BIND, STDB_PORT), given as argument
   or with the environment variable STDB_ENV_FILE;
2. the standard PostgreSQL environment variables (PGHOST, PGPORT,
   PGDATABASE, PGUSER, PGPASSWORD) or ~/.pgpass.

Usage:

    import stdb_pg
    db = stdb_pg.connect(env_file="../docker/.env")
    prcp = db.get_ts(p_id=[49], variable_id=[11], start="1990-01-01")

Command line (connection test and summary):

    python stdb_pg.py --env ../docker/.env
"""

from __future__ import annotations

import argparse
import os
import re
import time
from dataclasses import dataclass, field
from pathlib import Path

import numpy as np
import pandas as pd
import psycopg

SMALL_TABLES = ["operator", "project", "provider", "action", "variable", "attribute"]


# --------------------------------------------------------------------------- #
# Connection parameters
# --------------------------------------------------------------------------- #
def read_env_file(path: str | os.PathLike) -> dict[str, str]:
    """Read KEY=VALUE lines (comments, blank lines and quotes are handled)."""
    out = {}
    for line in Path(path).expanduser().read_text().splitlines():
        line = line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        line = re.sub(r"^export\s+", "", line)
        key, val = line.split("=", 1)
        val = val.strip()
        if len(val) >= 2 and val[0] == val[-1] and val[0] in "'\"":
            val = val[1:-1]
        else:
            val = re.sub(r"\s+#.*$", "", val).strip()
        out[key.strip()] = val
    return out


def connection_params(env_file: str | os.PathLike | None = None, **overrides) -> dict:
    """libpq parameters from the .env file and/or the PG* environment variables."""
    params = {
        "host": os.environ.get("PGHOST", "127.0.0.1"),
        "port": int(os.environ.get("PGPORT", "5432")),
        "dbname": os.environ.get("PGDATABASE", "spatiotemporal"),
        "user": os.environ.get("PGUSER", os.environ.get("USER", "")),
    }
    if os.environ.get("PGPASSWORD"):
        params["password"] = os.environ["PGPASSWORD"]
    env_file = env_file or os.environ.get("STDB_ENV_FILE")
    if env_file:
        env = read_env_file(env_file)
        mapping = {"POSTGRES_DB": "dbname", "POSTGRES_USER": "user",
                   "POSTGRES_PASSWORD": "password", "STDB_BIND": "host", "STDB_PORT": "port"}
        for k, p in mapping.items():
            if env.get(k):
                params[p] = env[k]
        if params["host"] in ("0.0.0.0", ""):
            params["host"] = "127.0.0.1"
        params["port"] = int(params["port"])
    params.update({k: v for k, v in overrides.items() if v is not None})
    return params


# --------------------------------------------------------------------------- #
# Database object
# --------------------------------------------------------------------------- #
_PRCP_ATTR = {
    "A": "1 report of 6-hour precipitation amount",
    "B": "Summation of 2 reports of 6-hour precipitation amount",
    "C": "Summation of 3 reports of 6-hour precipitation amount",
    "D": "Summation of 4 reports of 6-hour precipitation amount",
    "E": "1 report of 12-hour precipitation amount",
    "F": "Summation of 2 reports of 12-hour precipitation amount",
    "G": "1 report of 24-hour precipitation amount",
    "H": "Reported 0 but precipitation occurred in hourly obs (incomplete)",
    "I": "No precipitation data and no occurrence reported",
}


def _naive_utc(s: pd.Series) -> pd.Series:
    s = pd.to_datetime(s, utc=True)
    return s.dt.tz_convert("UTC").dt.tz_localize(None)


def _id_columns(df: pd.DataFrame) -> pd.DataFrame:
    """id -> ID (as in the R object `db`) and nullable integer ids."""
    df = df.rename(columns={"id": "ID"})
    for c in df.columns:
        if c == "ID" or c.endswith("_id"):
            df[c] = pd.to_numeric(df[c], errors="coerce").astype("Int32")
    return df


@dataclass
class SpatioTemporalPG:
    params: dict
    tables: dict[str, pd.DataFrame] = field(default_factory=dict)
    availability: pd.DataFrame = field(default=None, repr=False)  # variable_id, p_id, year, n
    time_range: tuple = (None, None)
    n_valid: int = 0
    source: str = ""

    # ---- low level ------------------------------------------------------- #
    def connect(self) -> psycopg.Connection:
        return psycopg.connect(**self.params, connect_timeout=10)

    def query(self, sql: str, params=None) -> pd.DataFrame:
        """Run a query and return a DataFrame (one connection per query:
        safe with the several threads/sessions of a Panel server)."""
        with self.connect() as con, con.cursor() as cur:
            cur.execute(sql, params)
            cols = [d.name for d in cur.description]
            return pd.DataFrame(cur.fetchall(), columns=cols)

    # ---- loading --------------------------------------------------------- #
    def load(self, verbose: bool = False) -> "SpatioTemporalPG":
        t0 = time.time()
        existing = set(self.query(
            "SELECT table_name FROM information_schema.tables "
            "WHERE table_schema = current_schema()")["table_name"])
        missing = {"p", "ts", "variable"} - existing
        if missing:
            raise RuntimeError(f"tables {sorted(missing)} not found in database {self.params['dbname']}")

        tables = {}
        for t in SMALL_TABLES:
            if t in existing:
                df = _id_columns(self.query(f'SELECT * FROM "{t}" ORDER BY id'))
                if "timestamptz" in df:
                    df["timestamptz"] = _naive_utc(df["timestamptz"])
                tables[t] = df
        # stations: geometry -> lon/lat (EPSG:4326)
        pcols = self.query(
            "SELECT column_name FROM information_schema.columns "
            "WHERE table_schema = current_schema() AND table_name = 'p' AND udt_name <> 'geometry' "
            "ORDER BY ordinal_position")["column_name"].tolist()
        sel = ", ".join(f'"{c}"' for c in pcols)
        p = self.query(f"SELECT {sel}, ST_X(ST_Transform(geom, 4326)) AS lon, "
                       f"ST_Y(ST_Transform(geom, 4326)) AS lat FROM p ORDER BY id")
        tables["p"] = _id_columns(p)
        self.tables = tables

        # availability: valid values per variable, station and year (computed by the db)
        av = self.query(
            "SELECT variable_id, p_id, extract(year FROM timestamptz)::int AS year, count(*) AS n "
            "FROM ts WHERE value IS NOT NULL GROUP BY 1, 2, 3")
        self.availability = av.astype({"variable_id": "int32", "p_id": "int32",
                                       "year": "int16", "n": "int32"})
        rng = self.query("SELECT min(timestamptz) AS t0, max(timestamptz) AS t1 FROM ts")
        t0_, t1_ = _naive_utc(rng["t0"]).iloc[0], _naive_utc(rng["t1"]).iloc[0]
        self.time_range = (t0_, t1_)
        self.n_valid = int(self.availability["n"].sum())
        self.source = (f"postgresql://{self.params.get('user')}@{self.params.get('host')}:"
                       f"{self.params.get('port')}/{self.params.get('dbname')}")
        if verbose:
            print(f"[stdb_pg] loaded in {time.time() - t0:.1f}s from {self.source}", flush=True)
        return self

    # ---- convenience accessors (as stdb.SpatioTemporalDB) ---------------- #
    def __getitem__(self, k: str) -> pd.DataFrame:
        return self.tables[k]

    @property
    def p(self) -> pd.DataFrame:
        return self.tables["p"]

    @property
    def variable(self) -> pd.DataFrame:
        return self.tables["variable"]

    @property
    def provider(self) -> pd.DataFrame:
        return self.tables["provider"]

    def station_label(self) -> dict[int, str]:
        p = self.p
        col = "name2" if "name2" in p.columns else ("name" if "name" in p.columns else "ID")
        return dict(zip(p["ID"].astype(int), p[col].astype(str)))

    def variable_label(self) -> dict[int, str]:
        v = self.variable
        return dict(zip(v["ID"].astype(int), v["name"].astype(str)))

    def attr_legend(self, variable_name: str) -> dict[str, str]:
        return _PRCP_ATTR if variable_name.upper() == "PRCP" else {}

    def attr_values(self, variable_id: int, limit: int = 200) -> list[str]:
        """Distinct attrvalue of a variable (computed by the database)."""
        df = self.query("SELECT DISTINCT attrvalue FROM ts WHERE variable_id = %s "
                        "AND attrvalue IS NOT NULL LIMIT %s", (int(variable_id), int(limit) * 5))
        vals = sorted({str(v) for v in df["attrvalue"]}, key=lambda s: (len(s), s))
        return vals[:limit]

    # ---- R-like getters (mirror get_p / get_ts) -------------------------- #
    def get_p(self, provider_id=None, bbox=None) -> pd.DataFrame:
        p = self.p
        if provider_id:
            p = p[p["provider_id"].isin(list(provider_id))]
        if bbox is not None:
            x0, y0, x1, y1 = bbox
            p = p[p.lon.between(x0, x1) & p.lat.between(y0, y1)]
        return p

    def get_ts(self, p_id=None, variable_id=None, start=None, end=None,
               attrvalue=None, dropna=True) -> pd.DataFrame:
        """Time series of the selected stations/variables/period (query on the db)."""
        where, args = [], []
        if variable_id is not None:
            where.append("variable_id = ANY(%s)")
            args.append([int(v) for v in variable_id])
        if p_id is not None:
            where.append("p_id = ANY(%s)")
            args.append([int(v) for v in p_id])
        if start is not None:
            where.append("timestamptz >= %s")
            args.append(pd.Timestamp(start).tz_localize("UTC").to_pydatetime())
        if end is not None:
            where.append("timestamptz <= %s")
            args.append(pd.Timestamp(end).tz_localize("UTC").to_pydatetime())
        if attrvalue:
            where.append("attrvalue = ANY(%s)")
            args.append([str(v) for v in attrvalue])
        if dropna:
            where.append("value IS NOT NULL")
        sql = ("SELECT id, attribute_id, variable_id, timestamptz, p_id, value, attrvalue, action_id "
               "FROM ts" + (" WHERE " + " AND ".join(where) if where else "") +
               " ORDER BY variable_id, p_id, timestamptz")
        df = self.query(sql, args)
        if df.empty:
            df = pd.DataFrame(columns=["ID", "attribute_id", "variable_id", "timestamptz",
                                       "p_id", "value", "attrvalue", "action_id"])
            df["timestamptz"] = pd.to_datetime(df["timestamptz"])
            df["value"] = df["value"].astype(float)
            return df
        df = _id_columns(df)
        df["timestamptz"] = _naive_utc(df["timestamptz"])
        df["value"] = pd.to_numeric(df["value"], errors="coerce").astype(float)
        df["attrvalue"] = df["attrvalue"].astype("category")
        return df

    def schema(self) -> list[dict]:
        """Columns, types and foreign keys (same rule as the R README)."""
        cols = self.query(
            "SELECT table_name, column_name, CASE WHEN data_type = 'USER-DEFINED' THEN udt_name "
            "ELSE data_type END AS type FROM information_schema.columns "
            "WHERE table_schema = current_schema() AND table_name = ANY(%s) "
            "ORDER BY table_name, ordinal_position", (SMALL_TABLES + ["p", "ts"],))
        names = set(cols["table_name"])
        out = []
        for t in SMALL_TABLES + ["p", "ts"]:
            if t not in names:
                continue
            n = int(self.query(f'SELECT count(*) AS n FROM "{t}"')["n"].iloc[0])
            c_list = []
            for _, r in cols[cols.table_name == t].iterrows():
                c = "ID" if r.column_name == "id" else r.column_name
                ref = c[:-3] if c.endswith("_id") and c[:-3] in names else None
                c_list.append({"column": c, "type": r.type, "references": ref})
            out.append({"table": t, "rows": n, "columns": c_list})
        return out


def connect(env_file: str | os.PathLike | None = None, verbose: bool = False, **overrides) -> SpatioTemporalPG:
    """Connect to the database and read the small tables and the availability."""
    return SpatioTemporalPG(params=connection_params(env_file, **overrides)).load(verbose=verbose)


def _parse_description(desc: str) -> dict:
    """Parse 'KEY : value , KEY : value' (GSOD) or 'KEY : value ; ...' (SSOD) strings."""
    out = {}
    for part in re.split(r"\s[,;]\s", str(desc)):
        if " : " in part:
            k, v = part.split(" : ", 1)
            out[k.strip()] = v.strip()
    return out


if __name__ == "__main__":
    ap = argparse.ArgumentParser(description="Test the connection to a spatiotemporal PostgreSQL db")
    ap.add_argument("--env", default=None, help=".env file of inst/docker (default: STDB_ENV_FILE)")
    a = ap.parse_args()
    db = connect(a.env, verbose=True)
    print(f"stations: {len(db.p)}  variables: {len(db.variable)}  valid values: {db.n_valid:,}")
    print(f"period: {db.time_range[0]:%Y-%m-%d} -> {db.time_range[1]:%Y-%m-%d}")
