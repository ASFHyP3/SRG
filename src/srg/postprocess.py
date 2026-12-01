"""MintPy-style HDF5 files and browse images (PNG + KMZ) from an SRG SBAS or PS time-series product.

The HyP3 time_series job runs this before zipping (with --gnss), so every product already has hdf5/ and
browse/. It also runs on any downloaded, unzipped product, e.g. to change the threshold or add a pixel:

    python postprocess.py sbas --out-dir .                        # ./hdf5/ and ./browse/
    python postprocess.py sbas --out-dir . --lalo 53.43 -168.13   # also plot the time series at the volcano
    python postprocess.py sbas --out-dir . --gnss --ref-site OKCE # also compare with NGL GNSS

Input, in the product directory: dem, dem.rsc, parameters, sbas_list, geolist, stackmht, displacement, npts,
ref_locs, *.cc. Optional: orbtiming (incidence/azimuth angles, slant range and the orbit attributes),
elevation.dem.rsc (RLOOKS/ALOOKS), *.amp and *.int (per-pair files). waterMask and --gnss need internet.

hdf5/ (MintPy layout and attributes; LOS displacement in m, positive toward the satellite):
    timeseries.h5         timeseries (date, row, col), date, bperp
    velocity.h5           velocity, velocityStd, intercept, interceptStd, residue (linear fit of the time series)
    avgPhaseVelocity.h5   velocity from interferogram stacking (sbas stackmht)
    avgSpatialCoh.h5      mean coherence of all pairs
    avgAmplitude.h5       mean SAR amplitude
    geometryGeo.h5        height, incidenceAngle, azimuthAngle, slantRangeDistance, waterMask (True = land)
    numInvIfgram.h5       number of pairs with data at each pixel
    coherenceSpatialAvg.txt  pair list with mean coherence and baselines
The reference is the one sbas used (median of ref_locs); REF_Y/REF_X is the ref_locs point closest to 0.
Without ref_locs (sbas did no referencing) the data are referenced to the most coherent pixel.

browse/ (made from hdf5/ only; deformation maps masked where coherence < --coh-thresh and over water):
    elevation, avgCoherence, avgAmplitude, avgPhaseVelocity, velocity, velocityStd, dispCumulative (.png + .kmz)
    network.png, dispTimeseries.png (peak |velocity| land pixel, plus each --lalo pixel)
    <d1>_<d2>_amp.tif, <d1>_<d2>_wrapped_phase.kmz per pair, as the hyp3-isce2 products
    gnss_compare.png, gnss_velocity.png, gnss_rms.txt with --gnss
"""

import argparse
import datetime as dt
import logging
import re
import zipfile
from collections import deque
from dataclasses import dataclass
from pathlib import Path

import h5py
import matplotlib


matplotlib.use('Agg')
import matplotlib.colors as mcolors
import matplotlib.dates as mdates
import matplotlib.pyplot as plt
import numpy as np
from matplotlib import cm
from matplotlib.ticker import AutoMinorLocator, MaxNLocator
from mpl_toolkits.axes_grid1 import make_axes_locatable
from osgeo import gdal, osr


log = logging.getLogger(__name__)
gdal.UseExceptions()

# Sentinel-1 C-band, c / 5.405 GHz; same value as proc_home sentinel/burstparams.f90
WAVELENGTH_S1 = 0.05546576

# ASF global water mask (OpenStreetMap + ESA WorldCover, as in hyp3-isce2): 5x5 deg tiles, 1 = water
WATER_MASK_TILES = '/vsicurl/https://asf-dem-west.s3.amazonaws.com/WATER_MASK/TILES'


# ================================================================ 1. SRG binaries -> MintPy HDF5
@dataclass
class SrgProduct:
    """SBAS product read into memory; displacement in m, first epoch = 0."""

    product_dir: Path
    rsc: dict
    dates: list
    edges: list
    bperp: dict
    n_components: int
    dem: np.ndarray
    amplitude: np.ndarray
    stack_velocity: np.ndarray
    coherence: np.ndarray
    pair_coherence: dict
    displacement: np.ndarray
    ref_rc: np.ndarray
    wavelength: float

    @property
    def shape(self) -> tuple[int, int]:
        return self.rsc['FILE_LENGTH'], self.rsc['WIDTH']


def load_rsc(path: Path) -> dict:
    """Read a ROI_PAC-style .rsc key/value file."""
    rsc: dict = {}
    for line in Path(path).read_text().splitlines():
        parts = line.split()
        if len(parts) != 2:
            continue
        try:
            rsc[parts[0]] = float(parts[1]) if '.' in parts[1] or 'e' in parts[1].lower() else int(parts[1])
        except ValueError:
            rsc[parts[0]] = parts[1]
    return rsc


def read_bil(path: Path, nr: int, naz: int) -> tuple[np.ndarray, np.ndarray]:
    """Read a 2-band-per-line float32 file (.cc, stackmht): returns (band0, band1)."""
    data = np.fromfile(path, dtype=np.float32).reshape(naz, 2, nr)
    return data[:, 0, :], data[:, 1, :]


def parse_date(fname: str) -> dt.datetime:
    match = re.search(r'(\d{8})T', fname)
    if match is None:
        raise ValueError(f'no YYYYMMDDT date in {fname}')
    return dt.datetime.strptime(match.group(1), '%Y%m%d')


def epoch_bperp(edges: list, epochs: list) -> tuple[dict, int]:
    """Per-epoch Bperp by propagating pair Bperp through the network (each component starts at 0), demeaned."""
    adj: dict = {}
    for d1, d2, _, bp in edges:
        adj.setdefault(d1, []).append((d2, bp))
        adj.setdefault(d2, []).append((d1, -bp))
    bperp, n_comp = {}, 0
    for seed in epochs:
        if seed in bperp:
            continue
        n_comp += 1
        bperp[seed] = 0.0
        queue = deque([seed])
        while queue:
            cur = queue.popleft()
            for nxt, bp in adj.get(cur, []):
                if nxt not in bperp:
                    bperp[nxt] = bperp[cur] + bp
                    queue.append(nxt)
    mean_bp = np.mean(list(bperp.values()))
    return {k: v - mean_bp for k, v in bperp.items()}, n_comp


def load_product(product_dir: Path, wavelength: float = WAVELENGTH_S1) -> SrgProduct:
    """Read an SRG SBAS product directory.

    Args:
        product_dir: unzipped product (or the sbas work dir)
        wavelength: radar wavelength (m) to convert phase to LOS displacement, d = -phi * wavelength / (4 pi)

    Returns:
        the product in memory
    """
    product_dir = Path(product_dir)
    rsc = load_rsc(product_dir / 'dem.rsc')
    nr, naz = rsc['WIDTH'], rsc['FILE_LENGTH']
    _, _, nslc, _ = map(int, (product_dir / 'parameters').read_text().split())

    pairs = [line.split() for line in (product_dir / 'sbas_list').read_text().splitlines() if line.strip()]
    edges = [(parse_date(p[0]), parse_date(p[1]), float(p[2]), float(p[3])) for p in pairs]
    # geolist lists every SLC given to sbas, including epochs in no pair; sbas_list misses those
    geolist = product_dir / 'geolist'
    if geolist.exists():
        dates = sorted(parse_date(line) for line in geolist.read_text().splitlines() if line.strip())
    else:
        dates = sorted({d for e in edges for d in e[:2]})
    if len(dates) != nslc:
        raise ValueError(
            f'{len(dates)} epochs in {"geolist" if geolist.exists() else "sbas_list"} but parameters says {nslc} SLCs;'
            ' epochs in no pair are missing from sbas_list, put the job geolist in the product directory'
        )
    bperp, n_comp = epoch_bperp(edges, dates)

    amplitude, phase_rate = read_bil(product_dir / 'stackmht', nr, naz)  # phase_rate: sum(phi) / sum(dt), rad/day

    cc_files = sorted(product_dir.glob('*.cc'))
    cohsum, pair_coherence = np.zeros((naz, nr), dtype=np.float64), {}
    for f in cc_files:
        _, c = read_bil(f, nr, naz)
        cohsum += c
        pair_coherence[f.stem] = float(np.nanmean(c))
    coherence = (cohsum / max(len(cc_files), 1)).astype(np.float32)

    to_m = -wavelength / (4 * np.pi)
    stack_velocity = (phase_rate * to_m * 365.25).astype(np.float32)
    disp = np.fromfile(product_dir / 'displacement', dtype=np.float32).reshape(nslc - 1, naz, 2, nr)[:, :, 1, :]
    displacement = np.concatenate([np.zeros((1, naz, nr), np.float32), disp * to_m]).astype(np.float32)

    ref_file = product_dir / 'ref_locs'
    if ref_file.exists() and ref_file.stat().st_size > 0:
        ref_rc = np.loadtxt(ref_file, dtype=int).reshape(-1, 2)
    else:
        ref_rc = np.empty((0, 2), dtype=int)

    dem = np.fromfile(product_dir / 'dem', dtype=np.int16).reshape(naz, nr).astype(np.float32)
    return SrgProduct(
        product_dir,
        rsc,
        dates,
        edges,
        bperp,
        n_comp,
        dem,
        amplitude,
        stack_velocity,
        coherence,
        pair_coherence,
        displacement,
        ref_rc,
        wavelength,
    )


def linear_fit(dates: list, displacement: np.ndarray) -> dict[str, np.ndarray]:
    """Per-pixel OLS line to a displacement time series, as the MintPy velocity.h5 datasets.

    velocity, velocityStd in m/yr; intercept, interceptStd in m at the first date; residue = sqrt(sum resid^2) in m.
    """
    t = np.array([(d - dates[0]).days for d in dates], dtype=np.float64) / 365.25
    tc = t - t.mean()
    disp = displacement.astype(np.float64)
    mean = disp.mean(axis=0)
    slope = np.tensordot(tc, disp - mean, axes=1) / np.sum(tc**2)
    e2 = np.sum((disp - mean - slope[None] * tc[:, None, None]) ** 2, axis=0)
    var = e2 / max(len(t) - 2, 1)
    fit = {
        'velocity': slope,
        'velocityStd': np.sqrt(var / np.sum(tc**2)),
        'intercept': mean - slope * t.mean(),
        'interceptStd': np.sqrt(var * (1 / len(t) + t.mean() ** 2 / np.sum(tc**2))),
        'residue': np.sqrt(e2),
    }
    return {k: v.astype(np.float32) for k, v in fit.items()}


def orbit_direction(prod: SrgProduct) -> str:
    """ASCENDING/DESCENDING from local solar time; Sentinel-1 is dawn-dusk, ascending node ~18:00 LST."""
    first = (prod.product_dir / 'sbas_list').read_text().splitlines()[0]
    match = re.search(r'(\d{8}T\d{6})', first)
    if match is None:
        raise ValueError(f'no YYYYMMDDTHHMMSS time in sbas_list line: {first}')
    utc = dt.datetime.strptime(match.group(1), '%Y%m%dT%H%M%S')
    lon = prod.rsc['X_FIRST'] + prod.rsc['WIDTH'] * prod.rsc['X_STEP'] / 2
    lst = (utc.hour + utc.minute / 60 + lon / 15) % 24
    return 'ASCENDING' if 12 <= lst < 24 else 'DESCENDING'


def mintpy_metadata(prod: SrgProduct, orbit: str) -> dict:
    """Root attributes shared by all MintPy files; only values known from the product."""
    r = prod.rsc
    north, west = r['Y_FIRST'], r['X_FIRST']
    south, east = north + r['FILE_LENGTH'] * r['Y_STEP'], west + r['WIDTH'] * r['X_STEP']
    # scene corners in the order of MintPy prep_hyp3
    lats, lons = (
        ([south, south, north, north], [west, east, west, east])
        if orbit == 'ASCENDING'
        else ([north, north, south, south], [east, west, east, west])
    )
    # looks from the GSLC grid (elevation.dem.rsc) to the multilooked dem.rsc grid; MintPy scales
    # RLOOKS with x and ALOOKS with y, also for geocoded data
    gslc_rsc = prod.product_dir / 'elevation.dem.rsc'
    looks = {}
    if gslc_rsc.exists():
        g = load_rsc(gslc_rsc)
        looks = {'RLOOKS': round(r['X_STEP'] / g['X_STEP']), 'ALOOKS': round(r['Y_STEP'] / g['Y_STEP'])}
    d1, d2 = prod.dates[0], prod.dates[-1]
    return {
        'WIDTH': r['WIDTH'],
        'LENGTH': r['FILE_LENGTH'],
        'FILE_LENGTH': r['FILE_LENGTH'],
        'BANDS': 1,
        'INTERLEAVE': 'BSQ',
        **looks,
        **{f'LAT_REF{i + 1}': v for i, v in enumerate(lats)},
        **{f'LON_REF{i + 1}': v for i, v in enumerate(lons)},
        'X_FIRST': r['X_FIRST'],
        'X_STEP': r['X_STEP'],
        'X_UNIT': 'degrees',
        'Y_FIRST': r['Y_FIRST'],
        'Y_STEP': r['Y_STEP'],
        'Y_UNIT': 'degrees',
        'EPSG': 4326,
        'DATA_TYPE': 'float32',
        'PROCESSOR': 'srg',
        'PLATFORM': 'Sentinel-1',
        'WAVELENGTH': prod.wavelength,
        'ANTENNA_SIDE': -1,
        'ORBIT_DIRECTION': orbit,
        'beam_mode': 'IW',
        'unwrap_method': 'snaphu_mcf',
        'START_DATE': f'{d1:%Y%m%d}',
        'END_DATE': f'{d2:%Y%m%d}',
        'DATE12': f'{d1:%Y%m%d}_{d2:%Y%m%d}',
        # Bperp between the first and last epoch, from the pair Bperp propagated through the network
        'P_BASELINE_TOP_HDR': prod.bperp[d2] - prod.bperp[d1],
        'P_BASELINE_BOTTOM_HDR': prod.bperp[d2] - prod.bperp[d1],
        'SRG_N_REF_LOCS': len(prod.ref_rc),
        'PROJECT_NAME': prod.product_dir.name,
        'SRG_PRODUCT': prod.product_dir.name,
    }


def reference_pixel(prod: SrgProduct) -> tuple[int, int, str, bool]:
    """MintPy reference pixel (row, col), 0-based, and whether the data still need referencing to it.

    With ref_locs (1-based (x, y), as sbas.f90 reads phase(x, y, i)), sbas already referenced every interferogram
    to the median phase of those points, so the data are kept and the nominal pixel is the ref_locs point whose time
    series stays closest to 0. Without ref_locs (no referencing in sbas): highest 5x5 mean coherence, off the edges.
    """
    naz, nr = prod.shape
    if len(prod.ref_rc):
        rc = np.column_stack([np.clip(prod.ref_rc[:, 1] - 1, 0, naz - 1), np.clip(prod.ref_rc[:, 0] - 1, 0, nr - 1)])
        k = np.argmin(np.nanmean(prod.displacement[:, rc[:, 0], rc[:, 1]] ** 2, axis=0))
        return int(rc[k, 0]), int(rc[k, 1]), f'sbas reference: median of {len(rc)} ref_locs', False
    win, edge = 5, 5
    smooth = np.full(prod.shape, -np.inf)
    smooth[win // 2 : naz - win // 2, win // 2 : nr - win // 2] = np.lib.stride_tricks.sliding_window_view(
        prod.coherence, (win, win)
    ).mean(axis=(2, 3))
    smooth[:edge], smooth[-edge:], smooth[:, :edge], smooth[:, -edge:] = -np.inf, -np.inf, -np.inf, -np.inf
    row, col = np.unravel_index(np.argmax(smooth), prod.shape)
    return int(row), int(col), f'max {win}x{win} mean coherence, {edge}-px border excluded (ref_locs empty)', True


def los_geometry(prod: SrgProduct, orbtiming: Path) -> tuple[dict[str, np.ndarray], dict]:
    """Per-pixel LOS geometry from an .orbtiming state-vector file and the DEM, in MintPy conventions.

    LOS points from the ground to the satellite. incidenceAngle is from vertical; azimuthAngle is from north,
    anti-clockwise positive (S1 ascending ~ +102 deg); slantRangeDistance in m. Also returns the MintPy orbit
    attributes (HEADING, CENTER_LINE_UTC, EARTH_RADIUS, HEIGHT, STARTING_RANGE).
    """
    d = np.loadtxt(orbtiming, skiprows=4)
    t0 = d[:, 0].mean()
    coef = [np.polyfit(d[:, 0] - t0, d[:, j], 5) for j in range(1, 7)]  # x, y, z, vx, vy, vz

    def state(t):
        return (
            np.stack([np.polyval(coef[j], t) for j in range(3)], -1),
            np.stack([np.polyval(coef[j], t) for j in range(3, 6)], -1),
        )

    r = prod.rsc
    lon = np.radians(r['X_FIRST'] + (np.arange(r['WIDTH']) + 0.5) * r['X_STEP'])
    lat = np.radians(r['Y_FIRST'] + (np.arange(r['FILE_LENGTH']) + 0.5) * r['Y_STEP'])
    lon, lat = np.meshgrid(lon, lat)
    a, e2 = 6378137.0, 0.0066943799901499996
    n = a / np.sqrt(1 - e2 * np.sin(lat) ** 2)
    h = prod.dem.astype(np.float64)
    ground = np.stack(
        [(n + h) * np.cos(lat) * np.cos(lon), (n + h) * np.cos(lat) * np.sin(lon), (n * (1 - e2) + h) * np.sin(lat)], -1
    )

    t = np.zeros(prod.shape)
    for _ in range(10):  # Newton on zero Doppler: (ground - x) . v = 0
        x, v = state(t)
        t = t + np.einsum('...j,...j', ground - x, v) / np.einsum('...j,...j', v, v)
    x, _ = state(t)
    los = x - ground
    rng = np.linalg.norm(los, axis=-1)
    los = los / rng[..., None]
    east = np.stack([-np.sin(lon), np.cos(lon), np.zeros_like(lon)], -1)
    north = np.stack([-np.sin(lat) * np.cos(lon), -np.sin(lat) * np.sin(lon), np.cos(lat)], -1)
    up = np.stack([np.cos(lat) * np.cos(lon), np.cos(lat) * np.sin(lon), np.sin(lat)], -1)
    le, ln, lu = (np.einsum('...j,...j', los, b) for b in (east, north, up))
    geometry = {
        'incidenceAngle': np.degrees(np.arccos(lu)).astype(np.float32),
        'azimuthAngle': np.degrees(np.arctan2(-le, ln)).astype(np.float32),
        'slantRangeDistance': rng.astype(np.float32),
    }

    # MintPy orbit attributes at the scene center; HEADING clockwise from north, negative as in MintPy prep_hyp3
    c = (prod.shape[0] // 2, prod.shape[1] // 2)
    xc, vc = state(t[c])
    radius = np.linalg.norm(ground[c])
    orbit = {
        'HEADING': float(np.degrees(np.arctan2(vc @ east[c], vc @ north[c])) % 360 - 360),
        'CENTER_LINE_UTC': float(t0 + t[c]),
        'EARTH_RADIUS': float(radius),
        'HEIGHT': float(np.linalg.norm(xc) - radius),
        'STARTING_RANGE': float(rng.min()),
    }
    return geometry, orbit


def water_mask_tiles(west: float, south: float, east: float, north: float) -> list[str]:
    """ASF water-mask tiles covering a lon/lat box; tiles are named by their south-west corner."""
    lats = range(int(np.floor(south / 5)) * 5, int(np.ceil(north / 5)) * 5, 5)
    lons = range(int(np.floor(west / 5)) * 5, int(np.ceil(east / 5)) * 5, 5)
    return [
        f'{WATER_MASK_TILES}/{"n" if la >= 0 else "s"}{abs(la):02d}{"e" if lo >= 0 else "w"}{abs(lo):03d}.tif'
        for la in lats
        for lo in lons
    ]


def water_mask(rsc: dict) -> np.ndarray | None:
    """Land mask on the dem.rsc grid (True = land) from the ASF water-mask tiles; None if they cannot be read."""
    nr, naz = rsc['WIDTH'], rsc['FILE_LENGTH']
    west, north = rsc['X_FIRST'], rsc['Y_FIRST']
    east, south = west + nr * rsc['X_STEP'], north + naz * rsc['Y_STEP']
    tiles = water_mask_tiles(west, south, east, north)
    try:
        ds = gdal.Warp('', tiles, format='MEM', outputBounds=(west, south, east, north), width=nr, height=naz)
    except RuntimeError as e:
        log.warning(f'no water mask ({e}); geometryGeo.h5 has no waterMask')
        return None
    return ds.ReadAsArray() == 0


def write_h5(out_file: Path, datasets: dict, meta: dict, units: dict | None = None) -> Path:
    """Write datasets + stringified root attributes (MintPy layout); `units` sets per-dataset UNIT."""
    with h5py.File(out_file, 'w') as f:
        for key, val in datasets.items():
            f.create_dataset(key, data=val, chunks=True if np.ndim(val) == 3 else None)
            if units and key in units:
                f[key].attrs['UNIT'] = units[key]
        for key, val in meta.items():
            f.attrs[key] = str(val)
    return out_file


def export_hdf5(prod: SrgProduct, out_dir: Path, orbit: str) -> list[Path]:
    """Write the MintPy-style HDF5 files (and coherenceSpatialAvg.txt) for a loaded product.

    Args:
        prod: loaded product
        out_dir: output directory
        orbit: 'ASCENDING' or 'DESCENDING'

    Returns:
        written files
    """
    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    meta = mintpy_metadata(prod, orbit)
    row, col, how, subtract = reference_pixel(prod)
    r = prod.rsc
    meta.update(
        {
            'REF_Y': row,
            'REF_X': col,
            'REF_LAT': r['Y_FIRST'] + (row + 0.5) * r['Y_STEP'],
            'REF_LON': r['X_FIRST'] + (col + 0.5) * r['X_STEP'],
            'SRG_REF_METHOD': how,
        }
    )
    ts = prod.displacement - prod.displacement[:, row : row + 1, col : col + 1] if subtract else prod.displacement
    dates = np.array([f'{d:%Y%m%d}' for d in prod.dates], dtype='S8')
    bperp = np.array([prod.bperp[d] for d in prod.dates], dtype=np.float32)
    velocity = linear_fit(prod.dates, ts)
    npts = np.fromfile(prod.product_dir / 'npts', dtype=np.int32).reshape(prod.shape).astype(np.float32)

    # incidence/azimuth angle and slant range need the orbit; products without 'orbtiming' get height only
    geometry = {'height': prod.dem}
    orbtiming = prod.product_dir / 'orbtiming'
    if orbtiming.exists():
        los, orbit_meta = los_geometry(prod, orbtiming)
        geometry.update(los)
        meta.update(orbit_meta)
        # MintPy reads it from any geocoded file in place of RANGE_PIXEL_SIZE-based geometry
        meta['CENTER_INCIDENCE_ANGLE'] = float(np.nanmedian(geometry['incidenceAngle']))
    else:
        log.info('no orbtiming in the product: geometryGeo.h5 has height only')
    land = water_mask(prod.rsc)
    if land is not None:
        geometry['waterMask'] = land
    if prod.n_components > 1:
        log.warning(f'pair network has {prod.n_components} disconnected components')

    files = [
        write_h5(
            out_dir / 'timeseries.h5',
            {'timeseries': ts, 'date': dates, 'bperp': bperp},
            {**meta, 'FILE_TYPE': 'timeseries', 'UNIT': 'm', 'REF_DATE': dates[0].decode(), 'BANDS': len(dates)},
        ),
        write_h5(
            out_dir / 'velocity.h5',
            velocity,
            {**meta, 'FILE_TYPE': 'velocity', 'UNIT': 'm/year', 'REF_DATE': dates[0].decode()},
            {'velocity': 'm/year', 'velocityStd': 'm/year', 'intercept': 'm', 'interceptStd': 'm', 'residue': 'm'},
        ),
        # interferogram stacking (sum phase / sum time, from sbas stackmht), referenced like the time series
        write_h5(
            out_dir / 'avgPhaseVelocity.h5',
            {'velocity': prod.stack_velocity - prod.stack_velocity[row, col] * subtract},
            {**meta, 'FILE_TYPE': 'velocity', 'UNIT': 'm/year'},
        ),
        write_h5(
            out_dir / 'avgSpatialCoh.h5',
            {'coherence': prod.coherence},
            {**meta, 'FILE_TYPE': 'coherence', 'UNIT': '1', 'NO_DATA_VALUE': 0},  # 0 outside the GSLC footprint
        ),
        # mean SAR amplitude (sbas stackmht band 1); not a standard MintPy file, used for browse shading
        write_h5(
            out_dir / 'avgAmplitude.h5', {'amplitude': prod.amplitude}, {**meta, 'FILE_TYPE': 'amplitude', 'UNIT': '1'}
        ),
        write_h5(out_dir / 'geometryGeo.h5', geometry, {**meta, 'FILE_TYPE': 'geometry', 'UNIT': 'm'}),
        # number of interferograms with data at each pixel (sbas npts)
        write_h5(out_dir / 'numInvIfgram.h5', {'mask': npts}, {**meta, 'FILE_TYPE': 'mask', 'UNIT': '1'}),
    ]

    # pair list + mean coherence, MintPy coherenceSpatialAvg.txt format
    lines = ['#\tDATE12\t\tMean\tBtemp/days\tBperp/m\t\tNum']
    for i, (d1, d2, tbase, pbase) in enumerate(prod.edges):
        key = f'{d1:%Y%m%d}_{d2:%Y%m%d}'
        lines.append(f'{key}\t{prod.pair_coherence.get(key, np.nan):.4f}\t{tbase:8.0f}\t{pbase:8.1f}\t{i}')
    (out_dir / 'coherenceSpatialAvg.txt').write_text('\n'.join(lines) + '\n')
    return [*files, out_dir / 'coherenceSpatialAvg.txt']


# ================================================================ 2. MintPy HDF5 -> browse images
def read_h5(path: Path, dataset: str, index=()) -> np.ndarray:
    """Read one dataset (optionally a slice) from a MintPy HDF5 file."""
    with h5py.File(path) as f:
        return f[dataset][index]


def display_mask(h5_dir: Path, coh_thresh: float) -> np.ndarray:
    """Pixels shown in the browse maps: mean coherence > coh_thresh, and land when geometryGeo.h5 has waterMask."""
    mask = read_h5(h5_dir / 'avgSpatialCoh.h5', 'coherence') > coh_thresh
    with h5py.File(h5_dir / 'geometryGeo.h5') as f:
        if 'waterMask' in f:
            mask &= f['waterMask'][:]
    return mask


def hillshade(dem: np.ndarray, vert_exag: float = 1, azdeg: float = 315, altdeg: float = 45, k: float = 0.75):
    """DEM -> grayscale illumination in [1-k, 1]; k < 1 keeps shaded slopes from going black under the colors."""
    return 1 - k * (1 - mcolors.LightSource(azdeg=azdeg, altdeg=altdeg).hillshade(dem, vert_exag=vert_exag))


def normalize_amp(amp: np.ndarray, exponent: float = 0.3, denom_fac: float = 2.0) -> np.ndarray:
    """SAR amplitude -> [0,1] shade: power-law compress + mean-normalize."""
    bright = np.power(np.abs(amp), exponent)
    return np.clip(bright / (np.mean(bright[bright > 0]) * denom_fac), 0, 1)


def blend_multiply(data, cmap, vmin, vmax, shade) -> np.ndarray:
    """Colormap `data` then multiply by `shade` in [0,1] -> (naz, nr, 4) RGBA, NaN transparent."""
    rgba = plt.get_cmap(cmap)(plt.Normalize(vmin, vmax)(data))
    rgba[..., :3] *= shade[..., None]
    rgba[..., 3] = np.isfinite(data)
    return rgba


def add_colorbar(im, ax, label='m', extend='both', size='4%', pad=0.1, cticks=None):
    cax = make_axes_locatable(ax).append_axes('right', size=size, pad=pad)
    cb = plt.colorbar(im, cax=cax, label=label, extend=extend)
    if cticks is not None:
        cb.locator = MaxNLocator(nbins=cticks)
        cb.update_ticks()
    return cb


def image_show(data, ax, extent, cmap='viridis', vlim=(None, None), clabel='', shade=None, anntext=None, cticks=None):
    """shade=None: plain imshow; shade=array in [0,1]: blend_multiply."""
    vmin = vlim[0] if vlim[0] is not None else np.nanmin(data)
    vmax = vlim[1] if vlim[1] is not None else np.nanmax(data)
    if shade is None:
        im = ax.imshow(data, extent=extent, cmap=cmap, vmin=vmin, vmax=vmax, interpolation='none')
    else:
        ax.imshow(shade, extent=extent, cmap='gray', vmin=0, vmax=1, interpolation='none')
        ax.imshow(blend_multiply(data, cmap, vmin, vmax, shade), extent=extent, interpolation='none')
        im = cm.ScalarMappable(norm=plt.Normalize(vmin, vmax), cmap=cmap)
    extend = ('min' if np.nanmin(data) < vmin else '') + ('max' if np.nanmax(data) > vmax else '')
    extend = 'both' if extend == 'minmax' else (extend or 'neither')
    add_colorbar(im, ax, label=clabel, extend=extend, cticks=cticks)
    ax.xaxis.set_major_locator(MaxNLocator(nbins=4))
    ax.yaxis.set_major_locator(MaxNLocator(nbins=4))
    if anntext is not None:
        ax.text(
            0.025,
            0.05,
            anntext,
            fontsize=11,
            transform=ax.transAxes,
            bbox={'boxstyle': 'round,pad=0.3', 'fc': 'whitesmoke', 'ec': 'k', 'lw': 0.8, 'alpha': 0.85},
        )
    return ax, im


def get_vlim(data, maskin=None, q=(0.002, 0.998)) -> tuple[float, float]:
    """Symmetric +/- limit from the quantile range, optionally restricted by maskin."""
    d = data[maskin] if maskin is not None and maskin.any() else data
    v = np.nanmax(np.abs(np.nanquantile(d, q)))
    return (-v, v)


def write_kmz(data, extent, cmap, vlim, label, out_path: Path, shade=None) -> Path:
    """Georeferenced KMZ: GroundOverlay raster + lower-left legend ScreenOverlay."""
    vmin, vmax = vlim
    name = out_path.stem
    img_name, leg_name = f'{name}_raster.png', f'{name}_legend.png'
    img_path, leg_path = out_path.with_name(img_name), out_path.with_name(leg_name)

    if shade is None:
        plt.imsave(img_path, data, cmap=cmap, vmin=vmin, vmax=vmax)
    else:
        plt.imsave(img_path, np.clip(blend_multiply(data, cmap, vmin, vmax, shade), 0, 1))

    fig = plt.figure(figsize=(0.8, 1.2))
    cax = fig.add_axes((0.3, 0.05, 0.18, 0.9))
    cb = plt.colorbar(cm.ScalarMappable(norm=plt.Normalize(vmin, vmax), cmap=cmap), cax=cax)
    cb.set_label(label, color='white', fontsize=8)
    cb.ax.tick_params(labelsize=7, color='white')
    plt.setp(plt.getp(cb.ax.axes, 'yticklabels'), color='white')
    fig.savefig(leg_path, dpi=150, transparent=True)
    plt.close(fig)

    west, east, south, north = extent
    kml = f"""<?xml version="1.0" encoding="UTF-8"?>
<kml xmlns="http://www.opengis.net/kml/2.2">
<Document>
  <name>{name}</name>
  <GroundOverlay>
    <name>{name}</name>
    <Icon><href>{img_name}</href></Icon>
    <LatLonBox><north>{north}</north><south>{south}</south><east>{east}</east><west>{west}</west></LatLonBox>
  </GroundOverlay>
  <ScreenOverlay>
    <name>legend</name>
    <Icon><href>{leg_name}</href></Icon>
    <overlayXY x="0" y="0" xunits="fraction" yunits="fraction"/>
    <screenXY x="0.02" y="0.02" xunits="fraction" yunits="fraction"/>
    <size x="0" y="0" xunits="fraction" yunits="fraction"/>
  </ScreenOverlay>
</Document>
</kml>"""
    with zipfile.ZipFile(out_path, 'w', zipfile.ZIP_DEFLATED) as z:
        z.writestr('doc.kml', kml)
        z.write(img_path, img_name)
        z.write(leg_path, leg_name)
    img_path.unlink()
    leg_path.unlink()
    return out_path


def plot_network(dates, bperp, pairs, coh_thresh: float, out_path: Path) -> None:
    """Pair network: epochs at their Bperp, pairs colored by mean coherence (from coherenceSpatialAvg.txt)."""
    n_bins = 256
    norm = plt.Normalize(0.2, 1.0)
    n_low = int(n_bins * norm(coh_thresh))
    colors = np.vstack(
        (
            plt.get_cmap('Reds_r', n_low)(np.linspace(0.0, 0.7, n_low)),
            plt.get_cmap('Blues', n_bins - n_low)(np.linspace(0.3, 1.0, n_bins - n_low)),
        )
    )
    cmap_net = mcolors.LinearSegmentedColormap.from_list('split_cmap', colors)
    bp = dict(zip(dates, bperp, strict=True))

    fig, ax = plt.subplots(figsize=[8, 4])
    ax.scatter(dates, bperp, ec='k', fc='orange', s=50, zorder=2)
    for d1, d2, coh in pairs:
        ax.plot([d1, d2], [bp[d1], bp[d2]], color=cmap_net(norm(coh)), lw=2, zorder=1, alpha=0.85)
    ax.set_ylabel('Perp Baseline (m)')
    ax.set_title('Interferogram Network')
    ax.xaxis.set_major_locator(mdates.YearLocator())
    ax.xaxis.set_major_formatter(mdates.DateFormatter('%Y'))
    ax.xaxis.set_minor_locator(mdates.MonthLocator())
    ax.yaxis.set_major_locator(MaxNLocator(nbins=8, steps=[1, 2, 2.5, 5, 10]))
    ax.yaxis.set_minor_locator(AutoMinorLocator(2))
    ax.tick_params(axis='both', which='major', direction='in', length=5, width=1.2, top=True, right=True)
    ax.tick_params(axis='both', which='minor', direction='in', length=3, width=1, top=True, right=True)
    add_colorbar(
        cm.ScalarMappable(norm=norm, cmap=cmap_net),
        ax,
        label='Avg Spatial Coherence',
        extend='neither',
        size='2.5%',
        pad=0.15,
    )
    ax.text(
        0.025,
        0.05,
        f'{len(dates)} epochs, {len(pairs)} pairs',
        fontsize=11,
        transform=ax.transAxes,
        bbox={'boxstyle': 'round,pad=0.3', 'fc': 'whitesmoke', 'ec': 'k', 'lw': 0.8, 'alpha': 0.85},
    )
    fig.savefig(out_path, dpi=150, bbox_inches='tight')
    plt.close(fig)


def make_browse(h5_dir: Path, out_dir: Path, coh_thresh: float = 0.3, lalo=None) -> list[Path]:
    """Write browse PNGs, plus a KMZ for every 2-D map, from the MintPy HDF5 files only.

    Args:
        h5_dir: directory written by export_hdf5
        out_dir: output directory
        coh_thresh: mean-coherence threshold for color limits, pixel search and network colors
        lalo: [(lat, lon), ...] extra time-series pixels (e.g. the volcano); None = peak pixel only

    Returns:
        written files
    """
    h5_dir, out_dir = Path(h5_dir), Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    plt.rcParams.update({'font.size': 13})

    ts_file = h5_dir / 'timeseries.h5'
    with h5py.File(ts_file) as f:
        meta = {k: str(v) for k, v in f.attrs.items()}
        dates = [dt.datetime.strptime(d.decode(), '%Y%m%d') for d in f['date'][:]]
        bperp = f['bperp'][:]
        final = f['timeseries'][-1]
    naz, nr = int(meta['LENGTH']), int(meta['WIDTH'])
    x0, dx, y0, dy = (float(meta[k]) for k in ('X_FIRST', 'X_STEP', 'Y_FIRST', 'Y_STEP'))
    extent = [x0, x0 + nr * dx, y0 + naz * dy, y0]
    ref_y, ref_x = int(meta['REF_Y']), int(meta['REF_X'])
    ref_lonlat = (x0 + (ref_x + 0.5) * dx, y0 + (ref_y + 0.5) * dy)

    velocity = read_h5(h5_dir / 'velocity.h5', 'velocity')
    velocity_std = read_h5(h5_dir / 'velocity.h5', 'velocityStd')
    stack_velocity = read_h5(h5_dir / 'avgPhaseVelocity.h5', 'velocity')
    coherence = read_h5(h5_dir / 'avgSpatialCoh.h5', 'coherence')
    namp = normalize_amp(read_h5(h5_dir / 'avgAmplitude.h5', 'amplitude'))
    height = read_h5(h5_dir / 'geometryGeo.h5', 'height')
    demshade = hillshade(height)
    coh_mask = display_mask(h5_dir, coh_thresh)  # also land only, so the peak pixel ignores the sea
    masked = {
        'stack_velocity': np.where(coh_mask, stack_velocity, np.nan),
        'velocity': np.where(coh_mask, velocity, np.nan),
        'final': np.where(coh_mask, final, np.nan),
        'velocity_std': np.where(coh_mask, velocity_std, np.nan),
    }

    # name, title, data, cmap, vlim, colorbar label, shade (png), shade (kmz), mark reference pixel
    maps = [
        ('elevation', 'Elevation', height, 'terrain', (None, None), 'meter', demshade, demshade, False),
        ('avgCoherence', 'Mean spatial coherence', coherence, 'viridis', (0, 1), 'coherence', None, None, False),
        ('avgAmplitude', 'Mean amplitude', namp, 'gray', (0, 1), 'normalized (-)', None, None, False),
        (
            'avgPhaseVelocity',
            'LOS velocity (interferogram stacking)',
            masked['stack_velocity'],
            'RdYlBu_r',
            get_vlim(stack_velocity, coh_mask),
            'm/year',
            demshade,
            namp,
            True,
        ),
        (
            'velocity',
            'LOS velocity (linear fit to time series)',
            masked['velocity'],
            'RdYlBu_r',
            get_vlim(velocity, coh_mask),
            'm/year',
            demshade,
            namp,
            True,
        ),
        (
            'dispCumulative',
            'Final cumulative LOS displacement',
            masked['final'],
            'RdYlBu_r',
            get_vlim(final, coh_mask),
            'm',
            demshade,
            namp,
            True,
        ),
        (
            'velocityStd',
            'LOS velocity standard error',
            masked['velocity_std'],
            'magma_r',
            (0, float(np.nanquantile(velocity_std, 0.998))),
            'm/year',
            demshade,
            None,
            False,
        ),
    ]

    written = []
    for name, title, data, cmap, vlim, label, shade, kmz_shade, mark_ref in maps:
        vlim = (np.nanmin(data) if vlim[0] is None else vlim[0], np.nanmax(data) if vlim[1] is None else vlim[1])
        fig, ax = plt.subplots()
        ax.set_title(title)
        ann = f'{meta.get("SRG_N_REF_LOCS", "0")} ref_locs' if name == 'avgAmplitude' else None
        image_show(data, ax, extent, cmap=cmap, vlim=vlim, clabel=label, shade=shade, anntext=ann)
        if mark_ref:
            ax.plot(*ref_lonlat, 'ks', ms=5, mfc='none')
        fig.savefig(out_dir / f'{name}.png', dpi=150, bbox_inches='tight')
        plt.close(fig)
        written += [
            out_dir / f'{name}.png',
            write_kmz(data, extent, cmap, vlim, label, out_dir / f'{name}.kmz', shade=kmz_shade),
        ]

    # network: pairs + mean coherence from coherenceSpatialAvg.txt
    rows = [line.split() for line in (h5_dir / 'coherenceSpatialAvg.txt').read_text().splitlines()]
    pairs = [
        (*(dt.datetime.strptime(d, '%Y%m%d') for d in row[0].split('_')), float(row[1]))
        for row in rows
        if row and not row[0].startswith('#')
    ]
    plot_network(dates, bperp, pairs, coh_thresh, out_dir / 'network.png')

    # pixel time series: highest |velocity| coherent pixel, plus the optional lalo pixels
    iy, ix = np.unravel_index(np.argmax(np.where(coh_mask, np.abs(velocity), -np.inf)), velocity.shape)
    pixels = [(int(iy), int(ix))]
    for lat, lon in lalo or []:
        row, col = round((lat - y0) / dy), round((lon - x0) / dx)
        pixels.append((int(np.clip(row, 1, naz - 2)), int(np.clip(col, 1, nr - 2))))

    # map panel width follows the map aspect so it fills the panel height
    map_w = 3.4 * (nr * abs(dx)) / (naz * abs(dy))
    fig, axs = plt.subplots(ncols=2, figsize=[map_w * 1.15 + 6.4, 4], gridspec_kw={'width_ratios': [map_w * 1.15, 6.4]})
    axs[0].set_title('Final LOS displacement')
    image_show(
        masked['final'],
        axs[0],
        extent,
        cmap='RdYlBu_r',
        vlim=get_vlim(final, coh_mask),
        clabel='m',
        shade=demshade,
        cticks=5,
    )
    axs[0].plot(*ref_lonlat, 'ks', ms=5, mfc='none')
    ax = axs[1]
    for k, (iyt, ixt) in enumerate(pixels):
        color = plt.get_cmap('tab10')(k % 10)
        box = np.s_[:, max(iyt - 1, 0) : iyt + 2, max(ixt - 1, 0) : ixt + 2]
        ts = read_h5(ts_file, 'timeseries', box).mean(axis=(1, 2))
        lat, lon = y0 + iyt * dy, x0 + ixt * dx
        axs[0].scatter(lon, lat, marker='^', ec='k', fc=color, s=50, zorder=3)
        label = f'{lat:.3f}°N, {lon:.3f}°E ({velocity[iyt, ixt]:.3f} m/yr)'
        ax.plot(dates, ts, color='grey', lw=2, marker='o', ms=6, mfc=color, mec='k', alpha=0.8, label=label)
    ax.legend(fontsize=10)
    ax.set_xlabel('date')
    ax.set_ylabel('LOS displacement (m)')
    ax.xaxis.set_major_locator(mdates.YearLocator())
    ax.xaxis.set_major_formatter(mdates.DateFormatter('%Y'))
    ax.xaxis.set_minor_locator(mdates.MonthLocator())
    ax.tick_params(axis='both', which='major', direction='in', length=5, width=1.2, top=True, right=True)
    ax.tick_params(axis='both', which='minor', direction='in', length=3, width=1, top=True, right=True)
    plt.tight_layout()
    fig.savefig(out_dir / 'dispTimeseries.png', dpi=150, bbox_inches='tight')
    plt.close(fig)
    return [*written, out_dir / 'network.png', out_dir / 'dispTimeseries.png']


# ================================================================ 3. interferograms -> amp GeoTIFF + wrapped-phase KMZ
def write_tif(data: np.ndarray, rsc: dict, out_path: Path) -> Path:
    """Float32 GeoTIFF on the dem.rsc lat/lon grid, as hyp3-isce2 (tiled, LZW, nodata 0)."""
    ds = gdal.GetDriverByName('GTiff').Create(
        str(out_path), data.shape[1], data.shape[0], 1, gdal.GDT_Float32, ['TILED=YES', 'COMPRESS=LZW']
    )
    ds.SetGeoTransform((rsc['X_FIRST'], rsc['X_STEP'], 0, rsc['Y_FIRST'], 0, rsc['Y_STEP']))
    srs = osr.SpatialReference()
    srs.ImportFromEPSG(4326)
    ds.SetProjection(srs.ExportToWkt())
    band = ds.GetRasterBand(1)
    band.SetNoDataValue(0)
    band.WriteArray(data.astype(np.float32))
    ds = None
    return out_path


def export_interferograms(product_dir: Path, out_dir: Path) -> list[Path]:
    """Per pair <d1>_<d2>_amp.tif (sqrt(amp1 * amp2)) and <d1>_<d2>_wrapped_phase.kmz, as hyp3-isce2 products.

    .amp and .int are complex64 (naz, nr): .amp real/imag = amplitude of the two SLCs (int/crossmul.f90).
    """
    rsc = load_rsc(product_dir / 'dem.rsc')
    nr, naz = rsc['WIDTH'], rsc['FILE_LENGTH']
    x0, dx, y0, dy = rsc['X_FIRST'], rsc['X_STEP'], rsc['Y_FIRST'], rsc['Y_STEP']
    extent = [x0, x0 + nr * dx, y0 + naz * dy, y0]
    amp_files = sorted(product_dir.glob('*.amp'))
    if amp_files:
        out_dir.mkdir(parents=True, exist_ok=True)
    written = []
    for amp_file in amp_files:
        pair = amp_file.stem
        amp = np.fromfile(amp_file, dtype=np.complex64).reshape(naz, nr)
        written.append(write_tif(np.sqrt(amp.real * amp.imag), rsc, out_dir / f'{pair}_amp.tif'))
        igram = np.fromfile(product_dir / f'{pair}.int', dtype=np.complex64).reshape(naz, nr)
        phase = np.where(igram != 0, np.angle(igram), np.nan)
        written.append(write_kmz(phase, extent, 'jet', (-np.pi, np.pi), 'rad', out_dir / f'{pair}_wrapped_phase.kmz'))
    return written


# ================================================================ driver
def postprocess(
    product_dir: Path,
    out_dir: Path | None = None,
    coh_thresh: float = 0.3,
    lalo=None,
    wavelength: float = WAVELENGTH_S1,
    gnss: bool = False,
    ref_site: str | None = None,
) -> dict:
    """MintPy-style HDF5 into <out_dir>/hdf5, then browse images + KMZ from it and per-pair amp GeoTIFF +
    wrapped-phase KMZ into <out_dir>/browse.

    Args:
        product_dir: unzipped product directory
        out_dir: output root (default: product_dir)
        coh_thresh: mean-coherence threshold for color limits and pixel search
        lalo: [(lat, lon), ...] extra time-series pixels (e.g. the volcano); None = peak pixel only
        wavelength: radar wavelength (m)
        gnss: also compare with NGL GNSS (needs internet) into <out_dir>/browse/gnss_compare.png
        ref_site: GNSS reference site; None = the site nearest the InSAR reference pixel

    Returns:
        {'hdf5': [...], 'browse': [...]}
    """
    product_dir = Path(product_dir)
    out_dir = Path(out_dir) if out_dir else product_dir
    prod = load_product(product_dir, wavelength)
    orbit = orbit_direction(prod)
    log.info(
        f'{product_dir.name}: {len(prod.dates)} epochs, {len(prod.edges)} pairs, {orbit}, {len(prod.ref_rc)} ref_locs'
    )
    h5_files = export_hdf5(prod, out_dir / 'hdf5', orbit)
    del prod
    browse = make_browse(out_dir / 'hdf5', out_dir / 'browse', coh_thresh, lalo)
    browse += export_interferograms(product_dir, out_dir / 'browse')
    if gnss:
        from srg import gnss as gnss_mod

        browse += gnss_mod.compare(out_dir / 'hdf5', out_dir / 'browse', ref_site, coh_thresh)
    return {'hdf5': h5_files, 'browse': browse}


def main():
    """Entrypoint: python postprocess.py PRODUCT_DIR [options]; see the module docstring (--help)."""
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument('product_dir', type=Path, help='unzipped SRG product (or sbas/ps work) directory')
    parser.add_argument('--out-dir', type=Path, default=None, help='output root (default: product_dir)')
    parser.add_argument(
        '--coh-thresh',
        type=float,
        default=0.3,
        help='browse maps hide pixels with mean coherence below this (default: 0.3)',
    )
    parser.add_argument(
        '--lalo',
        type=float,
        nargs=2,
        action='append',
        metavar=('LAT', 'LON'),
        default=None,
        help='add a dispTimeseries pixel, e.g. the volcano; repeatable (the peak |velocity| pixel is always shown)',
    )
    parser.add_argument(
        '--wavelength', type=float, default=WAVELENGTH_S1, help='radar wavelength in m (default: Sentinel-1)'
    )
    parser.add_argument(
        '--gnss', action='store_true', help='also compare with NGL GNSS sites in the scene (needs internet)'
    )
    parser.add_argument('--ref-site', default=None, help='GNSS reference site (default: nearest to InSAR ref pixel)')
    args = parser.parse_args()
    logging.basicConfig(level=logging.INFO, format='%(message)s')
    out = postprocess(
        args.product_dir, args.out_dir, args.coh_thresh, args.lalo, args.wavelength, args.gnss, args.ref_site
    )
    for kind, files in out.items():
        if files:
            print(f'{kind}: {len(files)} files in {files[0].parent}')


if __name__ == '__main__':
    main()
