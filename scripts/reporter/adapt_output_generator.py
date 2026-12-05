import json
import sys
from pathlib import Path
from typing import Any, TextIO, Final

import click

REF_SEPARATOR: Final[str] = '\nAlso here:\n'


class ProjectSourceCode:
    def __init__(self) -> None:
        self._source_lines: dict[Path, list[str]] = {}

    def get_line(self, filename: str, line_number: int) -> str:
        line_index = line_number - 1
        path = Path(filename)

        if path not in self._source_lines:
            if not path.is_absolute():
                print(f'WARNING: attempting to read source code via relative path "{path}"', file=sys.stderr)

            try:
                with path.open(mode='rt') as f:
                    self._source_lines[path] = f.readlines()
            except FileNotFoundError:
                print(f'WARNING: file "{path}" not found', file=sys.stderr)
                return '<FILE NOT FOUND>'

        line = self._source_lines[path][line_index].strip().strip('{;').strip().strip('@')
        return line


def get_call_stack_entry(call: dict[str, Any], source_code: ProjectSourceCode) -> str:
    assert isinstance(call, dict), str(type(call))

    return f'  File "{call["file"]}", line {call["line"]}, in {call["name"]}\n' \
           f'    {source_code.get_line(filename=call["file"], line_number=int(call["line"]))}\n'


def get_call_stack(callstack: list[dict[str, Any]], source_code: ProjectSourceCode) -> str:
    result = ''
    for call in callstack:
        result += get_call_stack_entry(call, source_code)
    return result


def get_all_callstacks(
        callstacks: list[list[dict[str, Any]]],
        source_code: ProjectSourceCode,
        separator: str = '\n'
) -> str:
    return separator.join(map(lambda it: get_call_stack(it, source_code), callstacks))


def get_cf(cf: dict[str, Any]) -> str:
    return f'Name: {cf["name"]}, type: {cf["type"]}, file: {cf["file"]}, line: {cf["line"]}\n'


def get_global_const(global_const: dict[str, Any]) -> str:
    return f'Name: {global_const["name"]}, file: {global_const["file"]}, line: {global_const["line"]}\n'


def get_global_var(global_var: dict[str, Any]) -> str:
    return f'Name: {global_var["name"]}, file: {global_var["file"]}, line: {global_var["line"]}\n'


def get_cf_without_line(cf: dict[str, Any]) -> str:
    return f'Name: {cf["name"]}, type: {cf["type"]}, file: {cf["file"]}\n'


def get_all_cfs(cfs: list[dict[str, Any]]) -> str:
    result = ''
    for cf in cfs:
        result += get_cf(cf)
    return result


def get_df(df: dict[str, Any], source_code: ProjectSourceCode, include_name: bool = True) -> str:
    result = f'Name: {df["name"]}\n' if include_name else ''
    separator = '\nAlso in:\n'

    if declared := df.get('declared'):
        result += f'Declared:\n{get_all_callstacks(declared, source_code, separator=separator)}\n'
    if initialized := df.get('initialized'):
        result += f'Initialized:\n{get_all_callstacks(initialized, source_code, separator=separator)}\n'
    if used := df.get('used'):
        result += f'Used:\n{get_all_callstacks(used, source_code, separator=separator)}\n'

    return result


def get_all_dfs(dfs: list[dict[str, Any]], source_code: ProjectSourceCode) -> str:
    result = ''
    for df in dfs:
        result += get_df(df, source_code)
    return result


def get_df_ref(
        df_ref: dict[str, Any],
        source_code: ProjectSourceCode,
        include_declared: bool = False
) -> str:
    df = df_ref['df']
    name_str = f'{df_ref["true"]} as {df_ref["local"]}' if df_ref['true'] != df_ref['local'] else df_ref['local']

    conditions = get_conditions(df_ref.get("conditions", []))
    conditions_str = f' {conditions}' if conditions else ''

    result = f'DF {name_str}{conditions_str} in:\n{get_call_stack(df_ref["where"], source_code)}'

    if include_declared:
        result += f'\nNote: {df["name"]} declared in:\n{get_call_stack(df["declared"][0], source_code)}'

    return result


def get_index_range(
        index_range: dict[str, Any],
        source_code: ProjectSourceCode,
        include_declared: bool = False
) -> str:
    df_ref: dict[str, Any] = index_range['df']
    df: dict[str, Any] = df_ref['df']
    loop: dict[str, Any] = index_range['loop']

    result = (
            f'{get_df_ref(df_ref, source_code)}\n'
            + f'  from {index_range["true_lower"]} to {index_range["true_upper"]} with step {index_range["step"]}'
            + f' (with {loop["var"]} from {loop["first"]} to {loop["last"]},'
            + f' step {index_range["step"]} and offset {index_range["offset"]})\n'
    )

    if include_declared:
        result += f'\nNote: {df["name"]} declared in:\n{get_call_stack(df["declared"][0], source_code)}'

    return result


def get_df_ref_or_index_range(
        ref_or_index_range: dict[str, Any],
        source_code: ProjectSourceCode,
        include_declared: bool = False
) -> str:
    if 'loop' in ref_or_index_range:
        return get_index_range(ref_or_index_range, source_code, include_declared)

    if {'df', 'true', 'local', 'where'} <= ref_or_index_range.keys():
        return get_df_ref(ref_or_index_range, source_code, include_declared)

    raise NotImplementedError(f'Not a \'df_ref\' or \'index_range\': {ref_or_index_range}')


def get_for(for_: dict[str, Any], source_code: ProjectSourceCode) -> str:
    return (
            f'Loop for {for_["var"]} from {for_["first"]} to {for_["last"]}\n'
            + f'in:\n{get_call_stack(for_["where"], source_code)}'
    )


def get_conditions(conditions: list[str]) -> str:
    if not conditions:
        return ''

    if 1 == len(conditions):
        return f'when {conditions[0]} is true'

    return 'when ' + ', '.join(conditions[:-1]) + f' and {conditions[-1]} are true'


def get_identifier(
        identifier: dict[str, Any],
        source_code: ProjectSourceCode
) -> str:
    return f'Name: {identifier["name"]}\nAt: {get_call_stack_entry(identifier["call_stack_entry"], source_code)}'


def report_error(
        output_file: TextIO,
        templates_map: dict[str, str],
        source_code: ProjectSourceCode,
        error: dict[str, Any]
) -> None:
    error_code: str = error["error_code"]
    match error_code.upper():

        case 'SYN1':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["call_stack_entry"], source_code))
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
            )

        case 'SYN2':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cf_name",
                         error["details"]["call_stack_entry"]["name"])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["call_stack_entry"], source_code))
            )

        case 'SYN3':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cf_name",
                         error["details"]["cf"]["name"])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["call_stack_entry"], source_code))
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
            )

        case 'SYN4':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["call_stack_entry"], source_code))
            )

        case 'SYN5.1':
            output_file.write(
                (templates_map[error_code] + "\n")
            )

        case 'SYN5.2':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$identifier",
                         get_identifier(error["details"]["identifier"], source_code))
            )

        case 'SYN5.3':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$identifier",
                         get_identifier(error["details"]["identifier"], source_code))
            )

        case 'SYN5.4' | 'SYN5.5':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
            )

        case 'SYN5.6':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$identifier",
                         get_identifier(error["details"]["identifier"], source_code))
            )

        case 'SYN5.7' | 'SYN5.8':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$identifier",
                         get_identifier(error["details"]["identifier"], source_code))
            )

        case 'SYN6.1' | 'SYN6.2':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cfs",
                         get_all_cfs(error["details"]["cfs"]))
            )

        case 'SYN7':
            output_file.write(
                (templates_map[error_code] + "\n\n")
            )

        case 'SYN8.1' | 'SYN8.2' | 'SYN8.3' | 'SYN8.4' | 'SYN8.5':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$id_name",
                         error["details"]["identifier"]["name"])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["identifier"]["declared"], source_code))
            )

        case 'SYN9':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$id_name",
                         error["details"]["identifier"]["name"])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["identifier"]["declared"], source_code))
            )

        case 'SYN10':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
            )

        case 'SYN11':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$expr",
                         str(error["details"]["expression"]))
                .replace("$callstack",
                         get_call_stack(error["details"]["call_stack"], source_code))
            )

        case 'SYN12':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
            )

        case 'SYN13':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$constant_name",
                         error["details"]["first"]["name"])
                .replace("$first_def",
                         get_global_const(error["details"]["first"]))
                .replace("$second_def",
                         get_global_const(error["details"]["second"]))
            )

        case 'SYN14':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$function_name",
                         error["details"]["first"]["name"])
                .replace("$first_def",
                         get_cf(error["details"]["first"]))
                .replace("$second_def",
                         get_cf(error["details"]["second"]))
            )

        case 'SEM1':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace("$cf",
                         get_cf(error["details"]["cf"]))
                .replace('$identifier',
                         get_df(error["details"]["identifier"], source_code, include_name=False))
            )

        case 'SEM2.1':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$df_true",
                         error["details"]["initialized"]["true"])
                .replace("$initialized",
                         get_df_ref(error["details"]["initialized"], source_code, include_declared=True))
                .replace("$other_initializations",
                         REF_SEPARATOR.join(
                             get_df_ref_or_index_range(it, source_code) for it in
                             error["details"]["other_initializations"])
                         )
            )

        case 'SEM2.2':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace('$id_name',
                         error['details']['ranges'][0]['df']['df']['name'])
                .replace('$initialization_loop1',
                         get_index_range(error['details']['ranges'][0], source_code, include_declared=True))
                .replace('$initialization_loop2',
                         get_index_range(error['details']['ranges'][1], source_code))
            )

        case 'SEM3.1' | 'SEM3.1W' | 'SEM3.1E':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace('$df_true',
                         error['details']['used']['true'])
                .replace('$used',
                         get_df_ref(error['details']['used'], source_code, include_declared=True))
                .replace('$initialized',
                         REF_SEPARATOR.join(
                             get_df_ref_or_index_range(it, source_code) for it in error['details']['initialized']))
            )

        case 'SEM3.2':
            output_file.write(templates_map[error_code] + '\n')
            cycle = error['details'].get('cycle', [])
            for step, callstack in enumerate(cycle, start=1):
                output_file.write(f'Cycle vertex {step} of {len(cycle)}\n')
                output_file.write(get_call_stack(callstack, text_info))

        case 'SEM3.3' | 'SEM3.3W' | 'SEM3.3E':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace('$id_name',
                         error['details']['used']['df']['df']['name'])
                .replace('$used',
                         get_index_range(error['details']['used'], source_code, include_declared=True))
                .replace('$initialized',
                         REF_SEPARATOR.join(
                             get_df_ref_or_index_range(it, source_code) for it in error['details']['initialized']))
            )

        case 'SEM3.4':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM3.5':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM3.6':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM4':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace("$id_name",
                         error["details"]["identifier"]["name"])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["identifier"]["declared"], source_code))
            )

        case 'SEM5' | 'SEM6':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$bool",
                         str(error["details"]["type"]))
                .replace("$expr",
                         str(error["details"]["condition"]))
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["where"], source_code))
            )

        case 'SEM7':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace("$index",
                         str(error["details"]["arg_index"]))
                .replace("$expr",
                         str(error["details"]["bad_expr"]))
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["where"], source_code))
            )

        case 'SEM8':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace('$callstack',
                         get_call_stack(error['details']['where'], source_code))
            )

        case 'SEM9':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM10':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM11':
            output_file.write(
                (templates_map[error_code] + '\n')
            )

        case 'SEM13':
            output_file.write(
                (templates_map[error_code] + '\n')
                .replace("$global_var",
                         get_global_var(error['details']['global_var']))
            )

        case 'SEM_NEW1':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace('$argument_name', error['details']['argument_name'])
                .replace("$call_stack_entry",
                         get_call_stack_entry(error["details"]["where"], source_code))
            )
        case 'SEM_NEW2':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace('$type', error['details']['type'])
                .replace("$call_stack_entry", get_call_stack_entry(error['details']['where'], source_code))
            )
        case 'SEM_NEW3':
            output_file.write(
                (templates_map[error_code] + "\n")
                .replace('$df_true', error['details']['used']['true'])
                .replace('$expected_type', error['details']['expected_type'])
                .replace('$got_type', error['details']['got_type'])
                .replace('$used', get_df_ref(error['details']['used'], source_code, include_declared=True))
                .replace(
                    '$initialized',
                    REF_SEPARATOR.join(
                        get_call_stack(call_stack, source_code)
                        for call_stack in error['details']['used']['df']['initialized']))
            )

        case _:
            print(f'INTERNAL ERROR: error code "{error_code}" is not supported')


def report_errors(
        output_file: TextIO,
        templates_map: dict,
        source_code: ProjectSourceCode,
        error_list: list[dict[str, Any]]
) -> None:
    if not error_list:
        output_file.write("No errors found.\n")
        return

    output_file.write(f'Found {len(error_list)} errors:\n')

    error_number = 0
    for error in error_list:
        error_number += 1
        output_file.write(f'({error_number}) ')
        report_error(output_file, templates_map, source_code, error)


OPTION_PROJECT_DIR: Final[str] = '--project-dir'


@click.command()
@click.argument(
    'errors-file',
    required=False,
    type=click.Path(
        exists=True,
        file_okay=True,
        dir_okay=False,
        resolve_path=True,
        path_type=Path
    )
)
@click.option(
    '-o', '--output',
    required=False,
    help='Output file. If not specified, write to standard output.',
    default=None,
    type=click.Path(
        path_type=Path,
        resolve_path=True
    )
)
def main(
        errors_file: Path,
        output: Path
) -> None:
    with Path(__file__).parent.joinpath('report_templates.json').open(mode='rt') as templates_file:
        templates_map = json.load(templates_file)

    with errors_file.open(mode='rt') as errors_json:
        error_list = json.load(errors_json)

    source_code = ProjectSourceCode()

    report_errors(output or sys.stdout, templates_map, source_code, error_list)


if __name__ == '__main__':
    main(sys.argv[1:])
