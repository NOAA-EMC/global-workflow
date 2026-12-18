import os
from pathlib import Path
import subprocess

import pytest
import yaml


WORKFLOW = Path(__file__).resolve().parents[4] / '.github/workflows/ci_pr_run_tests.yaml'


@pytest.fixture(scope='module')
def jobs():
    with WORKFLOW.open() as stream:
        return yaml.safe_load(stream)['jobs']


def run_step(jobs, job, root, env_file):
    env = os.environ.copy()
    env.update(CI_RUN_ROOT=root, PR_NUMBER='5512', RUN_ID='b5cf432', GITHUB_ENV=str(env_file))
    script = jobs[job]['steps'][0]['run']
    return subprocess.run(['bash', '-eo', 'pipefail', '-c', script], env=env, capture_output=True, text=True)


@pytest.mark.parametrize('job', ['clone', 'build', 'run_tests'])
@pytest.mark.parametrize('padding', ['', ' \t'])
def test_define_paths(jobs, job, padding, tmp_path):
    root = tmp_path / 'runs with spaces'
    env_file = tmp_path / 'github_env'
    result = run_step(jobs, job, f'{padding}{root}{padding}', env_file)
    assert result.returncode == 0, result.stderr
    paths = dict(line.split('=', 1) for line in env_file.read_text().splitlines())
    pr_dir = root / 'PR_5512/b5cf432'
    assert paths['PR_DIR'] == str(pr_dir)
    assert paths['BUILD_ROOT'] == str(pr_dir / 'global-workflow')
    if job == 'run_tests':
        assert paths['RUNTESTS'] == str(pr_dir / 'RUNTESTS')


@pytest.mark.parametrize('job', ['clone', 'build', 'run_tests', 'cleanup'])
@pytest.mark.parametrize('root', ['', '  ', 'relative/path', '/absolute\npath'])
def test_invalid_root(jobs, job, root, tmp_path):
    result = run_step(jobs, job, root, tmp_path / 'github_env')
    assert result.returncode != 0
    assert 'CI_RUN_ROOT must be an absolute path' in result.stderr


def test_cleanup_uses_normalized_root(jobs, tmp_path):
    root = tmp_path / 'runs with spaces'
    pr_dir = root / 'PR_5512'
    pr_dir.mkdir(parents=True)
    other_dir = root / 'PR_5513'
    other_dir.mkdir()
    result = run_step(jobs, 'cleanup', f'  {root}  ', tmp_path / 'github_env')
    assert result.returncode == 0, result.stderr
    assert not pr_dir.exists()
    assert other_dir.exists()
