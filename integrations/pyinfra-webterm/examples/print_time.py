from pyinfra.operations import server

# Print the target's current time through the web terminal.
server.shell(
    name="Print server time",
    commands=["date '+%Y-%m-%d %H:%M:%S %Z (%z)' || date"],
)
