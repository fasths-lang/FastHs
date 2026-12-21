"""
Drop-in SolidLanguageServer adapter for Serena (https://github.com/oraios/serena)
using the native FastHs Language Server (`bin/fhsls --stdio`).

Enables Serena's LLM tools (`get_symbols_overview`, `find_symbol`,
`find_referencing_symbols`, `replace_symbol_body`, `rename_symbol`) on FastHs
and Haskell 2010 codebases with sub-second startup and zero external dependencies.
"""

import os
import pathlib
import shutil
from typing import Optional

from solidlsp.ls import SolidLanguageServer
from solidlsp.ls_config import LanguageServerConfig
from solidlsp.lsp_protocol_handler.lsp_types import InitializeParams
from solidlsp.lsp_protocol_handler.server import ProcessLaunchInfo
from solidlsp.settings import SolidLSPSettings


def _find_fhsls_binary(repo_root: str) -> str:
    env_bin = os.environ.get("FHSLS_PATH")
    if env_bin and os.path.isfile(env_bin):
        return env_bin
    exe = "fhsls.exe" if os.name == "nt" else "fhsls"
    local = os.path.join(repo_root, "bin", exe)
    if os.path.isfile(local):
        return local
    found = shutil.which(exe) or shutil.which("fhsls")
    if found:
        return found
    raise FileNotFoundError(
        "Could not locate 'fhsls'. Build it with `make bin/fhsls` or set FHSLS_PATH."
    )


class FastHsLanguageServer(SolidLanguageServer):
    """Serena SolidLanguageServer backend backed by native FastHs `fhsls`."""

    def __init__(
        self,
        config: LanguageServerConfig,
        repository_root_path: str,
        solidlsp_settings: SolidLSPSettings,
        fhsls_path: Optional[str] = None,
    ):
        binary = fhsls_path or _find_fhsls_binary(repository_root_path)
        env = dict(os.environ)
        if "FASTHS_DIR" not in env and os.path.isdir(os.path.join(repository_root_path, "lib")):
            env["FASTHS_DIR"] = repository_root_path
        super().__init__(
            config,
            repository_root_path,
            ProcessLaunchInfo(cmd=[binary, "--stdio"], cwd=repository_root_path, env=env),
            "fasths",
            solidlsp_settings,
        )

    @staticmethod
    def _get_initialize_params(repository_absolute_path: str) -> InitializeParams:
        root_uri = pathlib.Path(repository_absolute_path).as_uri()
        return {
            "processId": os.getpid(),
            "rootPath": repository_absolute_path,
            "rootUri": root_uri,
            "workspaceFolders": [
                {
                    "uri": root_uri,
                    "name": os.path.basename(repository_absolute_path),
                }
            ],
            "capabilities": {
                "textDocument": {
                    "documentSymbol": {
                        "hierarchicalDocumentSymbolSupport": True,
                    },
                    "definition": {"dynamicRegistration": False},
                    "references": {"dynamicRegistration": False},
                    "hover": {"contentFormat": ["markdown", "plaintext"]},
                    "rename": {"prepareSupport": True},
                },
                "workspace": {
                    "symbol": {"dynamicRegistration": False},
                },
            },
        }

    def _start_server(self) -> None:
        self.server.start()
        init_params = self._get_initialize_params(self.repository_root_path)
        self.server.send.initialize(init_params)
        self.server.notify.initialized({})
        self.completions_available.set()
