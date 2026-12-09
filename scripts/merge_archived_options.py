"""
Merge frozen predtimechart options from past seasons into the freshly generated options file, IN PLACE, so past
seasons' forecasts stay selectable in the dashboard.

predtimechart only lists the reference dates, targets, and locations of the one hub round named by `rounds_idx` in
predtimechart-config.yml. Past seasons' forecast and target JSON files are never regenerated, but they stay on the
ptc/data branch, so all they need is to be listed in the options file. Each archived options file is a copy of a
past season's published `predtimechart-options.json`.

The current season's options win wherever they conflict: the default target, location, date, models, intervals,
and x-axis range all come from the current file. Archived entries are only added.

Usage: python scripts/merge_archived_options.py OPTIONS_FILE ARCHIVED_OPTIONS_FILE [ARCHIVED_OPTIONS_FILE ...]
"""
import json
import sys
from pathlib import Path


def merge_options(current: dict, archived: dict) -> dict:
    # targets: add any archived target the current season doesn't have
    current_targets = {target['value'] for target in current['target_variables']}
    current['target_variables'] += [target for target in archived['target_variables']
                                    if target['value'] not in current_targets]

    # task ids (e.g., locations) per target: add archived values not already present
    for target, archived_task_ids in archived['task_ids'].items():
        target_task_ids = current['task_ids'].setdefault(target, {})
        for task_id, archived_values in archived_task_ids.items():
            values = target_task_ids.setdefault(task_id, [])
            present = {value['value'] for value in values}
            values += [value for value in archived_values if value['value'] not in present]

    # reference dates per target: sorted union
    for target, archived_dates in archived['available_as_ofs'].items():
        dates = current['available_as_ofs'].get(target, [])
        current['available_as_ofs'][target] = sorted(set(dates) | set(archived_dates))

    # models: add archived models after the current ones, keeping their urls
    current['models'] += [model for model in archived['models'] if model not in current['models']]
    for model, url in archived['model_urls'].items():
        current['model_urls'].setdefault(model, url)

    return current


def main():
    if len(sys.argv) < 3:
        sys.exit(__doc__)
    options_file = Path(sys.argv[1])
    options = json.loads(options_file.read_text())
    for archived_file in sys.argv[2:]:
        options = merge_options(options, json.loads(Path(archived_file).read_text()))
    options_file.write_text(json.dumps(options, indent=4))
    print(f'merged {len(sys.argv) - 2} archived options file(s) into {options_file}')


if __name__ == '__main__':
    main()
