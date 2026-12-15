from pyinfra.operations import files

# Upload a local file through the web terminal (base64 chunks over `run`).
# `src` is resolved relative to the directory pyinfra is invoked from.
files.put(
    name="Upload local .env",
    src="configures/.env",
    dest="/opt/app/.env",
    mode="600",
    create_remote_dir=True,
    force=False,
)
