"""
Convert a hub round's `sample` forecasts to `quantile` forecasts, IN PLACE, so that hub-dashboard-predtimechart (which
only plots quantiles) can visualize them.

Run this on a throwaway checkout of the hub, never on a working copy you care about. It:

1. patches `hub-config/tasks.json` for round ROUNDS_IDX: replaces each `sample` output_type with a `quantile` one
   (QUANTILE_LEVELS) and adds a `horizon` task id (predtimechart requires one to exist in `task_ids`);
2. rewrites every model-output file whose reference date belongs to that round: quantiles are computed across samples
   for each (reference_date, target, location, target_end_date), and a `horizon` column is added as the number of
   weeks between target_end_date and reference_date.

Usage: python scripts/samples_to_quantiles.py HUB_DIR [--rounds-idx N]
"""
import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd

QUANTILE_LEVELS = [0.025, 0.05, 0.1, 0.25, 0.5, 0.75, 0.9, 0.95, 0.975]
HORIZONS = list(range(-52, 53))  # generous: only the existence of the task id matters to predtimechart
TASK_ID_COLS = ['reference_date', 'target', 'location', 'target_end_date']
OUT_COLS = ['reference_date', 'target', 'horizon', 'target_end_date', 'location', 'output_type', 'output_type_id',
            'value']


def patch_tasks_json(hub_dir: Path, rounds_idx: int) -> set[str]:
    """Patches tasks.json in place. Returns the round's reference dates (ISO strings)."""
    tasks_file = hub_dir / 'hub-config' / 'tasks.json'
    tasks = json.loads(tasks_file.read_text())
    the_round = tasks['rounds'][rounds_idx]
    ref_dates = set()
    for model_task in the_round['model_tasks']:
        task_ids = model_task['task_ids']
        ref_dates |= set(task_ids['reference_date'].get('required') or [])
        ref_dates |= set(task_ids['reference_date'].get('optional') or [])
        task_ids.setdefault('horizon', {'required': None, 'optional': HORIZONS})
        sample = model_task['output_type'].pop('sample', None)
        if sample is not None:
            model_task['output_type']['quantile'] = {
                'is_required': sample.get('is_required', True),
                'output_type_id': {'required': QUANTILE_LEVELS},
                'value': sample['value'],
            }
    tasks_file.write_text(json.dumps(tasks, indent=2))
    return ref_dates


def samples_to_quantiles(df: pd.DataFrame) -> pd.DataFrame:
    """Returns `df` with its sample rows replaced by quantile rows. Non-sample rows are kept as-is."""
    samples = df[df['output_type'] == 'sample']
    others = df[df['output_type'] != 'sample']
    if samples.empty:
        return df

    quantiles = (samples.groupby(TASK_ID_COLS)['value']
                 .quantile(QUANTILE_LEVELS)
                 .rename_axis(TASK_ID_COLS + ['output_type_id'])
                 .reset_index())
    quantiles['output_type'] = 'quantile'
    out = pd.concat([others, quantiles], ignore_index=True)
    out['output_type_id'] = out['output_type_id'].astype(float)
    days = (pd.to_datetime(out['target_end_date']) - pd.to_datetime(out['reference_date'])).dt.days
    out['horizon'] = (days // 7).astype(np.int32)
    return out[OUT_COLS]


def convert_model_output(hub_dir: Path, ref_dates: set[str]) -> int:
    """Rewrites the round's model-output files in place. Returns the number of files converted."""
    n_converted = 0
    for path in sorted((hub_dir / 'model-output').glob('*/*')):
        if path.name[:10] not in ref_dates or path.suffix not in ('.parquet', '.csv'):
            continue
        if path.suffix == '.parquet':
            df = pd.read_parquet(path)
            samples_to_quantiles(df).to_parquet(path, index=False)
        else:
            df = pd.read_csv(path, dtype={'output_type_id': str, 'location': str})
            samples_to_quantiles(df).to_csv(path, index=False)
        n_converted += 1
    return n_converted


def main():
    parser = argparse.ArgumentParser(description=__doc__.split('\n\n')[0])
    parser.add_argument('hub_dir', type=Path)
    parser.add_argument('--rounds-idx', type=int, default=2)
    args = parser.parse_args()

    ref_dates = patch_tasks_json(args.hub_dir, args.rounds_idx)
    n_converted = convert_model_output(args.hub_dir, ref_dates)
    print(f'patched tasks.json round {args.rounds_idx}; converted {n_converted} model-output files')


if __name__ == '__main__':
    main()
