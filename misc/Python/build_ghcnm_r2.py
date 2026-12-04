#!/usr/bin/env python3
"""Compile GHCN-Monthly (GHCNm v4) hash-bucketed JSON shards, split catalogs,
and manifest for R2 object storage.

Usage:
  python3 misc/Python/build_ghcnm_r2.py --out-dir /tmp/ghcnm-r2
  python3 misc/Python/build_ghcnm_r2.py --out-dir /tmp/ghcnm-r2 --upload-r2
  python3 misc/Python/build_ghcnm_r2.py --out-dir /tmp/ghcnm-r2 --upload-only
"""
from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor, as_completed
import csv
import datetime as dt
import glob
import gzip
import hashlib
import io
import json
import math
import os
from pathlib import Path
import shutil
import subprocess
from typing import Any

import numpy as np
import pandas as pd

REPO_ROOT = Path(__file__).resolve().parents[2]
DEFAULT_SOURCE_DIR = REPO_ROOT / "www" / "data" / "tabs"

R2_PREFIX = "ghcnm/v1"

# WMO-No. 1203 / GHCNm trend eligibility invariants (matching utils/render_time_series_plot.R)
TREND_MIN_POINTS = 24
TREND_MIN_SPAN_YEARS = 30
TREND_MIN_COMPLETENESS = 0.80
TREND_MAX_GAP_YEARS = 10
ANNUAL_MIN_MONTHS = 10

TAVG_SCALE = 100  # 0.01 degC
PRCP_SCALE = 10   # 0.1 mm


def station_bucket_hash(sid: str) -> str:
    """FNV-1a 32-bit hash mod 1024 -> 3-hex bucket (000..3ff)."""
    h = 0x811C9DC5
    for ch in sid:
        h = ((h ^ ord(ch)) * 0x01000193) & 0xFFFFFFFF
    return f"{h & 0x3FF:03x}"


def clean_name(value: Any) -> str:
    if value is None:
        return ""
    s = str(value).strip()
    if len(s) >= 2 and s.startswith('"') and s.endswith('"'):
        s = s[1:-1].strip()
    return s


def clean_elev(value: Any) -> float | None:
    if value is None:
        return None
    try:
        v = float(value)
    except (TypeError, ValueError):
        return None
    if not math.isfinite(v) or v <= -900.0 or v >= 9000.0:
        return None
    return round(v, 1)


def write_deterministic_gz_json(path: Path, payload: Any) -> tuple[int, int, str]:
    raw_bytes = json.dumps(payload, separators=(",", ":"), ensure_ascii=False).encode("utf-8")
    buf = io.BytesIO()
    with gzip.GzipFile(filename="", mode="wb", compresslevel=9, fileobj=buf, mtime=0) as gz:
        gz.write(raw_bytes)
    gz_bytes = buf.getvalue()
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(gz_bytes)
    sha = hashlib.sha256(gz_bytes).hexdigest()
    return len(raw_bytes), len(gz_bytes), sha


def parse_countries_txt(path: Path) -> dict[str, str]:
    countries: dict[str, str] = {}
    for line in path.read_text(encoding="utf-8", errors="replace").splitlines():
        line = line.rstrip("\r\n")
        if len(line) < 4:
            continue
        code = line[:2].strip().upper()
        name = line[3:].strip()
        if code and name:
            countries[code] = name
    return dict(sorted(countries.items()))


def load_station_metadata(
    source_dir: Path,
    prec_parquet_meta: dict[str, tuple[str, float, float, float | None]],
) -> dict[str, dict[str, Any]]:
    meta: dict[str, dict[str, Any]] = {}

    # 1. Load prec_meta.csv first (has cleaner names, fallback elevations)
    prec_csv = source_dir / "prec_meta.csv"
    with prec_csv.open("r", encoding="utf-8", errors="replace", newline="") as f:
        for row in csv.DictReader(f):
            sid = (row.get("GHCN_ID") or "").strip()
            if not sid:
                continue
            try:
                lat = round(float(row["Latitude"]), 5)
                lon = round(float(row["Longitude"]), 5)
            except (TypeError, ValueError, KeyError):
                continue
            if not (math.isfinite(lat) and math.isfinite(lon)):
                continue
            meta[sid] = {
                "id": sid,
                "name": clean_name(row.get("Station_Name")) or sid,
                "cc": sid[:2],
                "lat": lat,
                "lon": lon,
                "elev": clean_elev(row.get("Elevation")),
            }

    # 2. Fill any stations only found inside prec_long.parquet
    for sid, (name, lat, lon, elev) in prec_parquet_meta.items():
        if sid not in meta:
            meta[sid] = {
                "id": sid,
                "name": name or sid,
                "cc": sid[:2],
                "lat": round(lat, 5),
                "lon": round(lon, 5),
                "elev": elev,
            }
        elif meta[sid]["elev"] is None and elev is not None:
            meta[sid]["elev"] = elev

    # 3. Overlay tavg_meta.csv (authoritative for TAVG stations, preserving valid elev fallback)
    tavg_csv = source_dir / "tavg_meta.csv"
    with tavg_csv.open("r", encoding="utf-8", errors="replace", newline="") as f:
        for row in csv.DictReader(f):
            sid = (row.get("ID") or "").strip()
            if not sid:
                continue
            try:
                lat = round(float(row["LATITUDE"]), 5)
                lon = round(float(row["LONGITUDE"]), 5)
            except (TypeError, ValueError, KeyError):
                continue
            if not (math.isfinite(lat) and math.isfinite(lon)):
                continue
            elev = clean_elev(row.get("STNELEV"))
            prev = meta.get(sid)
            if elev is None and prev is not None:
                elev = prev["elev"]
            name = clean_name(row.get("NAME")) or (prev["name"] if prev else sid)
            meta[sid] = {
                "id": sid,
                "name": name,
                "cc": sid[:2],
                "lat": lat,
                "lon": lon,
                "elev": elev,
            }

    return meta


def evaluate_ghcnm_trend(years: np.ndarray, values: np.ndarray) -> tuple[bool, float | None]:
    """Exact WMO 4-gate annual OLS trend evaluation."""
    n = int(len(years))
    if n < TREND_MIN_POINTS:
        return False, None
    y_min = int(years[0])
    y_max = int(years[-1])
    span = y_max - y_min + 1
    if span < TREND_MIN_SPAN_YEARS:
        return False, None
    completeness = n / span
    if completeness < TREND_MIN_COMPLETENESS:
        return False, None
    max_gap = int(np.max(np.diff(years) - 1)) if n >= 2 else 0
    if max_gap > TREND_MAX_GAP_YEARS:
        return False, None

    x = years.astype(np.float64)
    y = values.astype(np.float64)
    mx = float(np.mean(x))
    my = float(np.mean(y))
    dx = x - mx
    sxx = float(np.dot(dx, dx))
    if sxx <= 0.0:
        return False, None
    slope_yr = float(np.dot(dx, y - my)) / sxx
    return True, slope_yr * 10.0


def build_station_series_and_stats(
    years: np.ndarray,
    months: np.ndarray,
    scaled_vals: np.ndarray,
    is_precip: bool,
    scale: int,
) -> tuple[dict[str, Any], dict[str, Any]]:
    """Build compact {y, m} block and catalog stats from sorted (years, months) arrays."""
    uniq_yrs, yr_starts, yr_counts = np.unique(years, return_index=True, return_counts=True)
    y_list: list[int] = []
    m_list: list[list[int | None]] = []

    ann_years: list[int] = []
    ann_vals: list[float] = []
    ann_years_1961: list[int] = []
    ann_vals_1961: list[float] = []

    m_sum_all = np.zeros(12, dtype=np.float64)
    m_cnt_all = np.zeros(12, dtype=np.int32)
    m_sum_1961 = np.zeros(12, dtype=np.float64)
    m_cnt_1961 = np.zeros(12, dtype=np.int32)

    latest_ym = (0, 0)
    n_yrs = len(uniq_yrs)
    for i in range(n_yrs):
        yr = int(uniq_yrs[i])
        s = int(yr_starts[i])
        e = s + int(yr_counts[i])
        row: list[int | None] = [None] * 12
        valid_vals: list[int] = []
        for idx in range(s, e):
            mo = int(months[idx])
            v_int = int(scaled_vals[idx])
            row[mo - 1] = v_int
            valid_vals.append(v_int)
            m_sum_all[mo - 1] += v_int
            m_cnt_all[mo - 1] += 1
            if yr >= 1961:
                m_sum_1961[mo - 1] += v_int
                m_cnt_1961[mo - 1] += 1
            ym = (yr, mo)
            if ym > latest_ym:
                latest_ym = ym

        if valid_vals:
            y_list.append(yr)
            m_list.append(row)
            if len(valid_vals) >= ANNUAL_MIN_MONTHS:
                if is_precip:
                    ann_v = sum(valid_vals) / float(scale)
                else:
                    ann_v = (sum(valid_vals) / len(valid_vals)) / float(scale)
                ann_years.append(yr)
                ann_vals.append(ann_v)
                if yr >= 1961:
                    ann_years_1961.append(yr)
                    ann_vals_1961.append(ann_v)

    y0 = y_list[0]
    y1 = y_list[-1]

    # Period means: 1961..latest if >=1 obs in >=1961, else full station span
    use_1961_months = bool(np.any(m_cnt_1961 > 0))
    m_sums = m_sum_1961 if use_1961_months else m_sum_all
    m_cnts = m_cnt_1961 if use_1961_months else m_cnt_all
    monthly_means_12: list[int | None] = [
        int(round(m_sums[k] / m_cnts[k])) if m_cnts[k] > 0 else None
        for k in range(12)
    ]

    if ann_vals_1961:
        ann_mean_scaled = int(round((sum(ann_vals_1961) / len(ann_vals_1961)) * scale))
    elif ann_vals:
        ann_mean_scaled = int(round((sum(ann_vals) / len(ann_vals)) * scale))
    else:
        ann_mean_scaled = None

    if ann_years:
        eligible, slope_dec = evaluate_ghcnm_trend(
            np.asarray(ann_years, dtype=np.int32),
            np.asarray(ann_vals, dtype=np.float64),
        )
    else:
        eligible, slope_dec = False, None

    slope_scaled = int(round(slope_dec * scale)) if (eligible and slope_dec is not None) else None

    stats = {
        "y0": y0,
        "y1": y1,
        "latestYm": latest_ym,
        "annMean": ann_mean_scaled,
        "slopeDecade": slope_scaled,
        "trendEligible": 1 if eligible else 0,
        "monthlyMeans12": monthly_means_12,
    }
    return {"y": y_list, "m": m_list}, stats


def load_parquet_grouped(
    parquet_path: Path,
    is_precip: bool,
) -> tuple[
    dict[str, dict[str, Any]],
    dict[str, dict[str, Any]],
    tuple[int, int],
    dict[str, tuple[str, float, float, float | None]],
]:
    cols = ["ID", "YEAR", "MONTH", "VALUE"]
    if is_precip:
        cols += ["station_name", "latitude", "longitude", "elevation_m"]

    print(f"Reading {parquet_path.name}...", flush=True)
    df = pd.read_parquet(parquet_path, columns=cols)
    if is_precip:
        mask = df["VALUE"].notna() & (df["VALUE"] >= 0.0) & (df["VALUE"] <= 2000.0)
    else:
        mask = df["VALUE"].notna() & (df["VALUE"] > -90.0)
    df = df.loc[mask].copy()

    df["YEAR"] = pd.to_numeric(df["YEAR"], errors="coerce")
    df["MONTH"] = pd.to_numeric(df["MONTH"], errors="coerce")
    df = df.loc[
        df["YEAR"].notna()
        & df["MONTH"].notna()
        & (df["MONTH"] >= 1)
        & (df["MONTH"] <= 12)
        & (df["YEAR"] >= 1600)
        & (df["YEAR"] <= 2100)
    ]

    parquet_meta: dict[str, tuple[str, float, float, float | None]] = {}
    if is_precip:
        meta_df = df[["ID", "station_name", "latitude", "longitude", "elevation_m"]].drop_duplicates("ID")
        for row in meta_df.itertuples(index=False):
            sid = str(row.ID).strip()
            lat = float(row.latitude) if row.latitude is not None and math.isfinite(float(row.latitude)) else None
            lon = float(row.longitude) if row.longitude is not None and math.isfinite(float(row.longitude)) else None
            if sid and lat is not None and lon is not None:
                parquet_meta[sid] = (
                    clean_name(row.station_name),
                    lat,
                    lon,
                    clean_elev(row.elevation_m),
                )

    scale = PRCP_SCALE if is_precip else TAVG_SCALE
    id_codes, unique_ids = pd.factorize(df["ID"].astype(str), sort=True)
    years_all = df["YEAR"].to_numpy(dtype=np.int32)
    months_all = df["MONTH"].to_numpy(dtype=np.int8)
    vals_raw = df["VALUE"].to_numpy(dtype=np.float64)
    scaled_all = np.rint(vals_raw * scale).astype(np.int32)

    order = np.lexsort((months_all, years_all, id_codes))
    id_sorted = id_codes[order]
    yr_sorted = years_all[order]
    mo_sorted = months_all[order]
    val_sorted = scaled_all[order]

    split_idx = np.flatnonzero(np.diff(id_sorted)) + 1
    starts = np.concatenate(([0], split_idx))
    ends = np.concatenate((split_idx, [len(id_sorted)]))

    series_by_id: dict[str, dict[str, Any]] = {}
    stats_by_id: dict[str, dict[str, Any]] = {}
    global_latest = (0, 0)

    n_stations = len(unique_ids)
    for idx in range(n_stations):
        sid = str(unique_ids[id_sorted[starts[idx]]]).strip()
        s = int(starts[idx])
        e = int(ends[idx])
        block, st = build_station_series_and_stats(
            yr_sorted[s:e],
            mo_sorted[s:e],
            val_sorted[s:e],
            is_precip=is_precip,
            scale=scale,
        )
        series_by_id[sid] = block
        stats_by_id[sid] = st
        if st["latestYm"] > global_latest:
            global_latest = st["latestYm"]
        if (idx + 1) % 20000 == 0:
            print(f"  Processed {idx + 1:,}/{n_stations:,} stations...", flush=True)

    print(
        f"  {parquet_path.name}: {len(series_by_id):,} stations, "
        f"latest={global_latest[0]:04d}-{global_latest[1]:02d}",
        flush=True,
    )
    return series_by_id, stats_by_id, global_latest, parquet_meta


def build_catalog_payload(
    *,
    param_key: str,
    scale: int,
    latest_ym: str,
    countries_dict: dict[str, str],
    stats_by_id: dict[str, dict[str, Any]],
    other_ids: set[str],
    meta_by_id: dict[str, dict[str, Any]],
) -> dict[str, Any]:
    rows: list[list[Any]] = []
    for sid in sorted(stats_by_id.keys()):
        m = meta_by_id.get(sid)
        if not m:
            raise RuntimeError(f"Missing station metadata for compiled ID {sid}")
        elev = m["elev"]
        if elev is not None and (elev <= -900.0 or elev >= 9000.0):
            raise AssertionError(f"Sentinel elevation leaked for {sid}: {elev}")
        st = stats_by_id[sid]
        has_both = 1 if sid in other_ids else 0
        rows.append([
            sid,
            m["name"],
            m["cc"],
            m["lat"],
            m["lon"],
            elev,
            st["y0"],
            st["y1"],
            st["annMean"],
            st["slopeDecade"],
            st["trendEligible"],
            has_both,
            st["monthlyMeans12"],
        ])

    return {
        "v": 1,
        "param": param_key,
        "scale": scale,
        "latestYm": latest_ym,
        "countries": countries_dict,
        "stations": rows,
    }


def verify_catalogs_and_shards(
    *,
    tavg_ids: set[str],
    prcp_ids: set[str],
    tavg_catalog: dict[str, Any],
    prcp_catalog: dict[str, Any],
    buckets_written: dict[str, set[str]],
) -> None:
    """Verify catalog-vs-shard parity and absence of elevation sentinels."""
    for cat_name, cat, expected_ids in (
        ("catalog-tavg", tavg_catalog, tavg_ids),
        ("catalog-prcp", prcp_catalog, prcp_ids),
    ):
        cat_ids = {r[0] for r in cat["stations"]}
        if cat_ids != expected_ids:
            raise AssertionError(f"{cat_name} mismatch vs compiled shards: diff={len(cat_ids ^ expected_ids)}")
        for r in cat["stations"]:
            sid, elev = r[0], r[5]
            if elev is not None and (elev <= -900.0 or elev >= 9000.0):
                raise AssertionError(f"{cat_name} sentinel elevation for {sid}: {elev}")
            b = station_bucket_hash(sid)
            if sid not in buckets_written.get(b, set()):
                raise AssertionError(f"{cat_name} station {sid} missing from shard bucket {b}")


def _find_wrangler() -> str | None:
    found = shutil.which("wrangler")
    if found:
        return found
    candidates = sorted(
        glob.glob(str(Path.home() / ".npm" / "_npx" / "*" / "node_modules" / ".bin" / "wrangler")),
        key=lambda p: os.path.getmtime(p),
        reverse=True,
    )
    return candidates[0] if candidates else None


def _get_r2_bucket_name() -> str:
    return (os.environ.get("WMO_R2_BUCKET") or os.environ.get("R2_BUCKET") or "").strip()


def _build_s3_client():
    endpoint = (os.environ.get("WMO_R2_ENDPOINT") or os.environ.get("R2_ENDPOINT") or "").strip()
    bucket = _get_r2_bucket_name()
    access_key = (os.environ.get("WMO_R2_ACCESS_KEY_ID") or os.environ.get("R2_ACCESS_KEY_ID") or "").strip()
    secret_key = (os.environ.get("WMO_R2_SECRET_ACCESS_KEY") or os.environ.get("R2_SECRET_ACCESS_KEY") or "").strip()
    if not all([endpoint, bucket, access_key, secret_key]):
        return None
    import boto3
    from botocore.config import Config

    s3 = boto3.client(
        "s3",
        endpoint_url=endpoint,
        aws_access_key_id=access_key,
        aws_secret_access_key=secret_key,
        region_name="auto",
        config=Config(retries={"max_attempts": 4, "mode": "standard"}),
    )
    return s3, bucket


def _fetch_remote_r2_manifest(s3_ctx, bucket: str) -> dict[str, Any]:
    if s3_ctx is not None:
        s3, bkt = s3_ctx
        try:
            obj = s3.get_object(Bucket=bkt, Key=f"{R2_PREFIX}/manifest.json")
            return json.loads(obj["Body"].read().decode("utf-8"))
        except Exception:
            return {}
    public_base = (os.environ.get("R2_PUBLIC_BASE") or "").strip().rstrip("/")
    if not public_base:
        return {}
    try:
        import urllib.request

        req = urllib.request.Request(
            f"{public_base}/manifest.json",
            headers={"User-Agent": "ghcnm-shard-builder/1.0"},
        )
        with urllib.request.urlopen(req, timeout=10) as resp:
            if resp.status == 200:
                return json.loads(resp.read().decode("utf-8"))
    except Exception:
        pass
    return {}


def upload_r2_bundle(out_dir: Path, dry_run: bool = False, force_full: bool = False) -> None:
    r2_manifest_path = out_dir / "manifest.json"
    if not r2_manifest_path.exists():
        raise FileNotFoundError(f"Missing R2 manifest in {out_dir}")
    local_manifest = json.loads(r2_manifest_path.read_text(encoding="utf-8"))
    local_hashes: dict[str, str] = local_manifest.get("shardHashes") or {}

    s3_ctx = _build_s3_client()
    wrangler_bin = None if s3_ctx is not None else _find_wrangler()
    bucket = s3_ctx[1] if s3_ctx is not None else _get_r2_bucket_name()

    if not dry_run and s3_ctx is None and (wrangler_bin is None or not bucket):
        raise RuntimeError(
            "Missing R2 credentials (WMO_R2_ENDPOINT/R2_ENDPOINT, WMO_R2_BUCKET/R2_BUCKET, "
            "WMO_R2_ACCESS_KEY_ID, WMO_R2_SECRET_ACCESS_KEY) and no configured wrangler fallback."
        )

    remote_manifest = _fetch_remote_r2_manifest(s3_ctx, bucket)
    remote_hashes: dict[str, str] = {} if force_full else (remote_manifest.get("shardHashes") or {})

    manifest_updated = False
    for url_key in ("catalogTavgUrl", "catalogPrcpUrl", "shardBaseUrl"):
        if not local_manifest.get(url_key) and remote_manifest.get(url_key):
            local_manifest[url_key] = remote_manifest[url_key]
            manifest_updated = True
    if manifest_updated:
        r2_manifest_path.write_text(
            json.dumps(local_manifest, separators=(",", ":"), ensure_ascii=False) + "\n",
            encoding="utf-8",
        )
    manifest_bytes = r2_manifest_path.read_bytes()

    upload_items: list[tuple[str, Path, str, str]] = []
    for bucket_hex in sorted(local_hashes.keys()):
        if not force_full and remote_hashes.get(bucket_hex) == local_hashes.get(bucket_hex):
            continue
        p = out_dir / "shards" / f"{bucket_hex}.json.gz"
        if not p.exists():
            raise FileNotFoundError(f"Missing shard file: {p}")
        upload_items.append((
            f"{R2_PREFIX}/shards/{bucket_hex}.json.gz",
            p,
            "application/gzip",
            "public, max-age=86400, stale-while-revalidate=604800",
        ))

    for cat_name, sha_key in (("catalog-tavg.json.gz", "catalogTavgSha256"), ("catalog-prcp.json.gz", "catalogPrcpSha256")):
        if force_full or remote_manifest.get(sha_key) != local_manifest.get(sha_key):
            p = out_dir / cat_name
            upload_items.append((
                f"{R2_PREFIX}/{cat_name}",
                p,
                "application/gzip",
                "public, max-age=86400, stale-while-revalidate=604800",
            ))

    if not upload_items and remote_manifest.get("dataVersion") == local_manifest.get("dataVersion") and not force_full:
        print("R2 ghcnm/v1 already up to date (0 changed objects); skipping upload.", flush=True)
        return

    print(
        f"R2 upload plan: {len(upload_items)} shards/catalogs + manifest.json (dry_run={dry_run})",
        flush=True,
    )
    if dry_run:
        return

    if s3_ctx is not None:
        s3, bkt = s3_ctx

        def _put_s3(item: tuple[str, Path, str, str]) -> str:
            key, path, ctype, cc = item
            s3.put_object(
                Bucket=bkt,
                Key=key,
                Body=path.read_bytes(),
                ContentType=ctype,
                CacheControl=cc,
            )
            return key

        with ThreadPoolExecutor(max_workers=16) as pool:
            futs = [pool.submit(_put_s3, it) for it in upload_items]
            for idx, fut in enumerate(as_completed(futs), start=1):
                fut.result()
                if idx % 100 == 0 or idx == len(upload_items):
                    print(f"  [S3] Uploaded {idx}/{len(upload_items)} objects...", flush=True)

        # Upload manifest.json strictly last
        s3.put_object(
            Bucket=bkt,
            Key=f"{R2_PREFIX}/manifest.json",
            Body=manifest_bytes,
            ContentType="application/json; charset=utf-8",
            CacheControl="public, max-age=600",
        )
    else:
        assert wrangler_bin is not None

        def _put_wrangler(item: tuple[str, Path, str, str]) -> str:
            key, path, ctype, cc = item
            cmd = [
                wrangler_bin,
                "r2",
                "object",
                "put",
                f"{bucket}/{key}",
                "--file",
                str(path),
                "--content-type",
                ctype,
                "--cache-control",
                cc,
                "--remote",
            ]
            proc = subprocess.run(cmd, capture_output=True, text=True, check=False)
            if proc.returncode != 0:
                raise RuntimeError(f"wrangler put failed for {key}: {proc.stderr or proc.stdout}")
            return key

        with ThreadPoolExecutor(max_workers=12) as pool:
            futs = [pool.submit(_put_wrangler, it) for it in upload_items]
            for idx, fut in enumerate(as_completed(futs), start=1):
                fut.result()
                if idx % 50 == 0 or idx == len(upload_items):
                    print(f"  [wrangler] Uploaded {idx}/{len(upload_items)} objects...", flush=True)

        # Upload manifest.json strictly last
        _put_wrangler((
            f"{R2_PREFIX}/manifest.json",
            r2_manifest_path,
            "application/json; charset=utf-8",
            "public, max-age=600",
        ))

    print("R2 upload complete (manifest.json uploaded strictly last).", flush=True)


def run_build(source_dir: Path, out_dir: Path) -> None:
    countries_txt = source_dir / "ghcnd-countries.txt"
    tavg_parquet = source_dir / "tavg_long.parquet"
    prec_parquet = source_dir / "prec_long.parquet"
    for p in (countries_txt, tavg_parquet, prec_parquet):
        if not p.exists():
            raise FileNotFoundError(f"Required input missing: {p}")

    countries_dict = parse_countries_txt(countries_txt)
    if len(countries_dict) != 219:
        print(f"Warning: expected 219 countries in ghcnd-countries.txt, got {len(countries_dict)}", flush=True)

    tavg_series, tavg_stats, latest_tavg_tuple, _ = load_parquet_grouped(tavg_parquet, is_precip=False)
    prcp_series, prcp_stats, latest_prcp_tuple, prec_parquet_meta = load_parquet_grouped(prec_parquet, is_precip=True)

    meta_by_id = load_station_metadata(source_dir, prec_parquet_meta)

    tavg_ids = set(tavg_series.keys())
    prcp_ids = set(prcp_series.keys())
    all_ids = sorted(tavg_ids | prcp_ids)
    both_ids = tavg_ids & prcp_ids

    latest_tavg_ym = f"{latest_tavg_tuple[0]:04d}-{latest_tavg_tuple[1]:02d}"
    latest_prcp_ym = f"{latest_prcp_tuple[0]:04d}-{latest_prcp_tuple[1]:02d}"
    min_year = min(
        [st["y0"] for st in tavg_stats.values()] + [st["y0"] for st in prcp_stats.values()]
    )
    max_year = max(
        [st["y1"] for st in tavg_stats.values()] + [st["y1"] for st in prcp_stats.values()]
    )

    # Group stations into 1,024 FNV-1a buckets
    buckets: dict[str, dict[str, dict[str, Any]]] = {f"{i:03x}": {} for i in range(1024)}
    for sid in all_ids:
        b = station_bucket_hash(sid)
        entry: dict[str, Any] = {}
        if sid in tavg_series:
            entry["t"] = tavg_series[sid]
        if sid in prcp_series:
            entry["p"] = prcp_series[sid]
        buckets[b][sid] = entry

    shards_dir = out_dir / "shards"
    shards_dir.mkdir(parents=True, exist_ok=True)
    print("Writing 1,024 deterministic gzipped shards...", flush=True)

    shard_hashes: dict[str, str] = {}
    buckets_written: dict[str, set[str]] = {}
    total_shard_gz_bytes = 0

    def _write_bucket(item: tuple[str, dict[str, dict[str, Any]]]) -> tuple[str, int, str, set[str]]:
        b_hex, st_map = item
        payload = {"v": 1, "bucket": b_hex, "stations": st_map}
        _, gz_len, sha = write_deterministic_gz_json(shards_dir / f"{b_hex}.json.gz", payload)
        return b_hex, gz_len, sha, set(st_map.keys())

    with ThreadPoolExecutor(max_workers=8) as pool:
        for b_hex, gz_len, sha, sids in pool.map(_write_bucket, sorted(buckets.items())):
            shard_hashes[b_hex] = sha
            buckets_written[b_hex] = sids
            total_shard_gz_bytes += gz_len

    print(f"Wrote 1,024 shards ({total_shard_gz_bytes / (1024 * 1024):.2f} MiB gz total).", flush=True)

    # Build split catalogs
    tavg_catalog = build_catalog_payload(
        param_key="tavg",
        scale=TAVG_SCALE,
        latest_ym=latest_tavg_ym,
        countries_dict=countries_dict,
        stats_by_id=tavg_stats,
        other_ids=prcp_ids,
        meta_by_id=meta_by_id,
    )
    prcp_catalog = build_catalog_payload(
        param_key="prcp",
        scale=PRCP_SCALE,
        latest_ym=latest_prcp_ym,
        countries_dict=countries_dict,
        stats_by_id=prcp_stats,
        other_ids=tavg_ids,
        meta_by_id=meta_by_id,
    )

    _, tavg_cat_gz, tavg_cat_sha = write_deterministic_gz_json(out_dir / "catalog-tavg.json.gz", tavg_catalog)
    _, prcp_cat_gz, prcp_cat_sha = write_deterministic_gz_json(out_dir / "catalog-prcp.json.gz", prcp_catalog)
    print(
        f"Catalogs: catalog-tavg.json.gz ({tavg_cat_gz / 1024:.1f} KiB, {len(tavg_ids):,} stations), "
        f"catalog-prcp.json.gz ({prcp_cat_gz / 1024:.1f} KiB, {len(prcp_ids):,} stations)",
        flush=True,
    )

    verify_catalogs_and_shards(
        tavg_ids=tavg_ids,
        prcp_ids=prcp_ids,
        tavg_catalog=tavg_catalog,
        prcp_catalog=prcp_catalog,
        buckets_written=buckets_written,
    )

    data_version = hashlib.sha256(
        f"{tavg_cat_sha}:{prcp_cat_sha}".encode("ascii")
    ).hexdigest()[:12]
    generated_at = dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")
    tavg_trend_count = sum(1 for st in tavg_stats.values() if st["trendEligible"] == 1)
    prcp_trend_count = sum(1 for st in prcp_stats.values() if st["trendEligible"] == 1)

    r2_manifest: dict[str, Any] = {
        "v": 1,
        "dataVersion": data_version,
        "generatedAt": generated_at,
        "latestTavgYm": latest_tavg_ym,
        "latestPrcpYm": latest_prcp_ym,
        "tavgStationCount": len(tavg_ids),
        "prcpStationCount": len(prcp_ids),
        "bothStationCount": len(both_ids),
        "totalStationCount": len(all_ids),
        "countryCount": len(countries_dict),
        "tavgTrendEligibleCount": tavg_trend_count,
        "prcpTrendEligibleCount": prcp_trend_count,
        "minYear": min_year,
        "maxYear": max_year,
        "bucketCount": len(shard_hashes),
        "catalogTavgSha256": tavg_cat_sha,
        "catalogPrcpSha256": prcp_cat_sha,
        "shardHashes": shard_hashes,
    }
    public_base = (os.environ.get("R2_PUBLIC_BASE") or "").strip().rstrip("/")
    if public_base:
        r2_manifest["catalogTavgUrl"] = f"{public_base}/catalog-tavg.json.gz"
        r2_manifest["catalogPrcpUrl"] = f"{public_base}/catalog-prcp.json.gz"
        r2_manifest["shardBaseUrl"] = f"{public_base}/shards/"

    (out_dir / "manifest.json").write_text(
        json.dumps(r2_manifest, separators=(",", ":"), ensure_ascii=False) + "\n", encoding="utf-8"
    )
    print(f"Built GHCNm JSON shard bundle in {out_dir} (dataVersion={data_version}).", flush=True)


def main() -> int:
    parser = argparse.ArgumentParser(description="Build GHCNm JSON shards, split catalogs, and manifest.json for R2.")
    parser.add_argument("--source-dir", type=Path, default=DEFAULT_SOURCE_DIR, help="Path to www/data/tabs")
    parser.add_argument("--out-dir", type=Path, default=Path("/tmp/ghcnm-r2"), help="Output directory for shards & catalogs")
    parser.add_argument("--upload-r2", action="store_true", help="Upload built shards, catalogs, and manifest.json to R2")
    parser.add_argument("--upload-only", action="store_true", help="Skip compilation and upload existing --out-dir to R2")
    parser.add_argument("--dry-run", action="store_true", help="Print R2 upload plan without uploading")
    parser.add_argument("--force-full", action="store_true", help="Ignore remote manifest hashes and upload all objects")
    parser.add_argument("--r2-only", action="store_true", help="Build R2 shards, catalogs, and manifest.json")
    args = parser.parse_args()

    if not args.upload_only:
        run_build(args.source_dir, args.out_dir)

    if args.upload_r2 or args.upload_only:
        upload_r2_bundle(args.out_dir, dry_run=args.dry_run, force_full=args.force_full)

    return 0


if __name__ == "__main__":
    raise SystemExit(main())
