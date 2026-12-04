#!/usr/bin/env python3
"""Antigravity PreInvocation hook that tracks the active orchestrating model
and injects the current `Assisted-by: <AGENT_NAME>:<MODEL_VERSION>` Git trailer
on session start and whenever the model changes mid-session.
"""

import json
import re
import sys
from pathlib import Path


def detect_agent_name(payload: dict) -> str:
    for key in ("artifactDirectoryPath", "transcriptPath"):
        path = str(payload.get(key) or "")
        if "antigravity-cli" in path:
            return "Antigravity-CLI"
        if "antigravity-ide" in path:
            return "Antigravity-IDE"
        if "antigravity" in path:
            return "Antigravity"
    return "Antigravity"


def normalize_model_name(raw_model: str) -> str:
    # Preserve effort/variant labels (e.g. "Gemini 4 Neon (High)" -> "gemini-4-neon-high").
    slug = re.sub(r"[^a-zA-Z0-9._-]+", "-", raw_model.strip()).strip("-").lower()
    return slug or "unknown"


def main() -> None:
    try:
        payload = json.load(sys.stdin)
    except Exception:
        print("{}")
        return

    raw_model = str(payload.get("modelName") or "").strip()
    if not raw_model:
        print("{}")
        return

    agent_name = detect_agent_name(payload)
    model_slug = normalize_model_name(raw_model)
    agent_id = f"{agent_name}:{model_slug}"
    trailer = f"Assisted-by: {agent_id}"

    state_file = None
    artifact_dir = payload.get("artifactDirectoryPath")
    if artifact_dir:
        state_dir = Path(artifact_dir) / "scratch"
        try:
            state_dir.mkdir(parents=True, exist_ok=True)
            state_file = state_dir / "assisted_by_trailer.txt"
        except OSError:
            state_file = None

    previous_trailer = None
    if state_file and state_file.is_file():
        try:
            previous_trailer = state_file.read_text(encoding="utf-8").strip()
        except OSError:
            previous_trailer = None

    if previous_trailer == trailer:
        print("{}")
        return

    if state_file:
        try:
            state_file.write_text(trailer + "\n", encoding="utf-8")
        except OSError:
            pass

    auto_hint = (
        " (Model selection is `auto`; if you know your specific active model, "
        "use its slug instead of `auto`.)"
        if model_slug == "auto"
        else ""
    )
    note = (
        f"Active attribution identity (auto-detected from Antigravity "
        f"model `{raw_model}`): `{agent_id}`.{auto_hint} Include the exact "
        f"Git trailer `{trailer}` on all commits you create, and identify "
        f"yourself as `{agent_id}` in pull request bodies, issue/PR comments, "
        f"and review replies, until notified of a model change."
    )
    print(
        json.dumps(
            {
                "injectSteps": [
                    {
                        "systemMessage": {
                            "systemMessage": note,
                        }
                    }
                ]
            }
        )
    )


if __name__ == "__main__":
    main()
