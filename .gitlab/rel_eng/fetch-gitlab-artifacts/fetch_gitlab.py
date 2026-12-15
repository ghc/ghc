import logging
from pathlib import Path
import shutil
import subprocess
import time
import gitlab
import json
import zipfile

logging.basicConfig(level=logging.INFO)

def strip_prefix(s, prefix):
    if s.startswith(prefix):
        return s[len(prefix):]
    else:
        return None

do_not_distribute = set(["release-x86_64-linux-fedora43-release-hackage"])

def job_triple(job_name):
    bindists = {
        'release-x86_64-windows-release': 'x86_64-unknown-mingw32',
        'release-x86_64-windows-int_native-release': 'x86_64-unknown-mingw32-int_native',
        'release-x86_64-linux-rocky8-release': 'x86_64-rocky8-linux',
        'release-x86_64-linux-ubuntu24_04-release': 'x86_64-ubuntu24_04-linux',
        'release-x86_64-linux-ubuntu22_04-release': 'x86_64-ubuntu22_04-linux',
        'release-x86_64-linux-fedora43-release': 'x86_64-fedora43-linux',
        'release-x86_64-linux-fedora43-release+debug_info': 'x86_64-fedora43-linux-dwarf',
        'release-x86_64-linux-deb13-release': 'x86_64-deb13-linux',
        'release-x86_64-linux-deb12-release': 'x86_64-deb12-linux',
        'release-x86_64-linux-deb11-release': 'x86_64-deb11-linux',
        'release-x86_64-linux-deb11-release+debug_info': 'x86_64-deb11-linux-dwarf',
        'release-x86_64-linux-alpine3_12-release+fully_static+no_split_sections': 'x86_64-alpine3_12-linux-static',
        'release-x86_64-linux-alpine3_23-release+no_split_sections': 'x86_64-alpine3_23-linux',
        'release-x86_64-linux-alpine3_12-int_native-release+fully_static': 'x86_64-alpine3_12-linux-static-int_native',
        'release-x86_64-darwin-release': 'x86_64-apple-darwin',
        'release-x86_64-freebsd14-release+no_split_sections': 'x86_64-unknown-freebsd14',
        'release-i386-linux-deb13-release': 'i386-deb13-linux',
        'release-i386-linux-deb12-release': 'i386-deb12-linux',
        'release-i386-linux-deb11-release': 'i386-deb11-linux',
        'release-i386-linux-alpine3_23-release+no_split_sections': 'i386-alpine3_23-linux',
        'release-aarch64-linux-deb11-release': 'aarch64-deb11-linux',
        'release-aarch64-linux-deb12-release': 'aarch64-deb12-linux',
        'release-aarch64-linux-deb13-release': 'aarch64-deb13-linux',
        'release-aarch64-linux-alpine3_23-release+no_split_sections': 'aarch64-alpine3_23-linux',
        'release-aarch64-darwin-release': 'aarch64-apple-darwin',

        'source-tarball': 'src',
        'package-hadrian-bootstrap-sources': 'hadrian-bootstrap-sources',
        'doc-tarball': 'docs',
        'hackage-doc-tarball': 'hackage_docs',
    }

    # Some bindists use the +no_split_sections transformer due to upstream
    # toolchain bugs.
    bindists.update({
        f'{k}+no_split_sections': v
        for k,v in bindists.items()
    })

    if job_name in bindists:
        return bindists[job_name]
    else:
        #return strip_prefix(job.name, 'validate-')
        return None

class UnhandledJobException(Exception):
    # Raised when there is a release job in the pipeline but we don't explicitly handle it.
    def __init__(self, name):
        self.message = f"{name} is a release job but not downloaded"
        super().__init__(self.message)

class FetchFailed(Exception):
    def __init__(self, jobs):
        self.message = f"failed to fetch: {', '.join(jobs)}"
        super().__init__(self.message)

def retry(what, action, attempts=5):
    for attempt in range(1, attempts + 1):
        try:
            return action()
        except Exception as e:
            if attempt == attempts:
                raise
            delay = 15 * 2 ** (attempt - 1)
            logging.warning(f'{what} failed (attempt {attempt} of {attempts}): {e}; retrying in {delay}s')
            time.sleep(delay)

# from `man unzip`
CORRUPT_ZIP = {2, 3, 9, 51}

def fetch_zip(job, zip_name: Path, destdir: Path):
    if not (zip_name.exists() and zipfile.is_zipfile(zip_name)):
        logging.info(f'downloading archive {zip_name} for job {job.name} (job {job.id})...')
        partial = zip_name.with_name(zip_name.name + '.part')
        with open(partial, 'wb') as f:
            job.artifacts(streamed=True, action=f.write)
        partial.replace(zip_name)
    shutil.rmtree(destdir, ignore_errors=True)
    code = subprocess.run(['unzip', '-bo', zip_name, '-d', destdir]).returncode
    if code in CORRUPT_ZIP:
        zip_name.unlink()
        raise Exception(f'{zip_name} is damaged (unzip exit code {code})')
    if code > 1:
        raise Exception(f'unzip {zip_name} failed with exit code {code}')

def staging_dir(destdir: Path) -> Path:
    staging = Path(f'{destdir}-out')
    shutil.rmtree(staging, ignore_errors=True)
    staging.mkdir()
    return staging

OUTPUTS = {
    'package-hadrian-bootstrap-sources': 'hadrian-bootstrap-sources',
    'doc-tarball': 'docs',
    'hackage-doc-tarball': 'hackage_docs',
}

def fetch_artifacts(release: str, pipeline_id: int,
                    dest_dir: Path, gl: gitlab.Gitlab):
    dest_dir.mkdir(exist_ok=True)
    metadata = dest_dir / 'metadata.json'
    if metadata.exists():
        previous = json.loads(metadata.read_text()).get('pipeline_id')
        if previous != pipeline_id:
            raise Exception(f'{dest_dir} holds the artifacts of pipeline {previous}, not {pipeline_id}')
    with open(metadata, 'w') as out: json.dump({ "pipeline_id": pipeline_id }, out)

    proj = retry('getting ghc/ghc', lambda: gl.projects.get('ghc/ghc'))
    pipeline = retry(f'getting pipeline {pipeline_id}', lambda: proj.pipelines.get(pipeline_id))
    pipeline_jobs = retry('listing the pipeline jobs', lambda: pipeline.jobs.list(all=True))
    tmpdir = Path("fetch-gitlab")
    tmpdir.mkdir(exist_ok=True)
    failed = []
    for pipeline_job in pipeline_jobs:
        name = pipeline_job.name
        if len(pipeline_job.artifacts) == 0:
            logging.info(f'job {name} ({pipeline_job.id}) has no artifacts')
            continue

        triple = job_triple(name)
        if triple is None:
            if name.startswith("release") and not (name in do_not_distribute):
                raise(UnhandledJobException(name))
            logging.info(f'ignoring {name}')
            continue

        if name != 'source-tarball':
            dest = dest_dir / OUTPUTS.get(name, f'ghc-{release}-{triple}.tar.xz')
            if dest.exists():
                logging.info(f'{dest} already exists')
                continue

        try:
            job = retry(f'getting job {pipeline_job.id}', lambda: proj.jobs.get(pipeline_job.id))
            zip_name = tmpdir / f'{name}-{job.id}.zip'
            destdir = tmpdir / f'{name}-{job.id}'
            retry(f'fetching {name}', lambda: fetch_zip(job, zip_name, destdir))
            bindist_files = list(destdir.glob('ghc*.tar.xz'))

            if name == 'source-tarball':
                if len(bindist_files) == 0:
                    raise Exception('no tarballs in the artifact archive')
                for f in bindist_files:
                    logging.info(f'extracted {name} to {dest_dir / f.name}')
                    f.replace(dest_dir / f.name)
            elif name == 'package-hadrian-bootstrap-sources':
                all_bootstrap_sources = destdir / 'hadrian-bootstrap-sources-all.tar.gz'
                staging = staging_dir(destdir)
                subprocess.run(['tar', '-xf', all_bootstrap_sources, '-C', staging], check=True)
                staging.replace(dest)
                logging.info(f'extracted {name}/{all_bootstrap_sources} to {dest}')
            elif name == 'doc-tarball':
                staging = staging_dir(destdir)
                for f in destdir.glob('*.tar.xz'):
                    subprocess.run(['tar', '-xf', f, '-C', staging], check=True)
                    logging.info(f'extracted docs {f}')
                (destdir / 'docs' / 'index.html').replace(staging / 'index.html')
                for f in destdir.glob('*.pdf'):
                    f.replace(staging / f.name)
                staging.replace(dest)
                logging.info(f'moved docs to {dest}')
            elif name == 'hackage-doc-tarball':
                (destdir / 'hackage_docs').replace(dest)
                logging.info(f'moved hackage_docs to {dest}')
            else:
                if len(bindist_files) == 0:
                    raise Exception('no bindist in the artifact archive')
                bindist_files[0].replace(dest)
                logging.info(f'extracted {name} to {dest}')
        except Exception as e:
            logging.error(f'Error fetching job {name}: {e}')
            failed.append(name)

    if failed:
        raise FetchFailed(failed)

def main():
    import argparse
    parser = argparse.ArgumentParser()
    parser.add_argument('--pipeline', '-p', required=True, type=int, help="pipeline id")
    parser.add_argument('--release', '-r', required=True, type=str, help="release name")
    parser.add_argument('--output', '-o', type=Path, default=Path.cwd(), help="output directory")
    parser.add_argument('--debug', action='store_true', help="enable python-gitlab debug output")
    parser.add_argument('--profile', '-P', default='haskell',
                        help='python-gitlab.cfg profile name')
    args = parser.parse_args()
    gl = gitlab.Gitlab.from_config(args.profile)
    if args.debug:
        gl.enable_debug()
    fetch_artifacts(args.release, args.pipeline,
                    dest_dir=args.output, gl=gl)
