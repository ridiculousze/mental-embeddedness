from pathlib import Path


def load_config(path: str | Path) -> dict:
    """Load a YAML config, recursively resolving optional `extends` parents."""
    path = Path(path)
    config = _load_yaml(path)

    parent_path = config.pop("extends", None)
    if not parent_path:
        return config

    parent = load_config(Path(parent_path))

    return deep_merge(parent, config)


def deep_merge(base: dict, override: dict) -> dict:
    merged = dict(base)
    for key, value in override.items():
        if isinstance(value, dict) and isinstance(merged.get(key), dict):
            merged[key] = deep_merge(merged[key], value)
        else:
            merged[key] = value
    return merged


def _load_yaml(path: Path) -> dict:
    try:
        import yaml

        with path.open("r", encoding="utf-8") as f:
            return yaml.safe_load(f) or {}
    except ModuleNotFoundError:
        return _parse_simple_yaml(path.read_text(encoding="utf-8"))


def _parse_simple_yaml(text: str) -> dict:
    """Parse the small YAML subset used by this project's config templates."""
    lines = [
        (len(raw) - len(raw.lstrip(" ")), raw.strip())
        for raw in text.splitlines()
        if raw.strip() and not raw.strip().startswith("#")
    ]
    root: dict = {}
    stack: list[tuple[int, dict | list]] = [(-1, root)]

    for idx, (indent, line) in enumerate(lines):
        while stack and indent < stack[-1][0]:
            stack.pop()

        parent = stack[-1][1]
        if line.startswith("- "):
            if not isinstance(parent, list):
                raise ValueError(f"List item without list parent: {line}")
            parent.append(_coerce_value(line[2:].strip()))
            continue

        key, _, raw_value = line.partition(":")
        key = key.strip()
        raw_value = raw_value.strip()

        if raw_value:
            value = _coerce_value(raw_value)
        else:
            next_line = lines[idx + 1][1] if idx + 1 < len(lines) else ""
            value = [] if next_line.startswith("- ") else {}

        if not isinstance(parent, dict):
            raise ValueError(f"Mapping item inside list is unsupported: {line}")
        parent[key] = value

        if isinstance(value, (dict, list)):
            stack.append((indent + 2, value))

    return root


def _coerce_value(value: str):
    lowered = value.lower()
    if lowered == "true":
        return True
    if lowered == "false":
        return False
    if lowered == "null":
        return None
    try:
        return int(value)
    except ValueError:
        pass
    try:
        return float(value)
    except ValueError:
        return value
