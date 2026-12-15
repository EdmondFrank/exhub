"""pyinfra connector for ExHub's JumpServer web terminal.

Keep this module import-light: pyinfra imports every `pyinfra.connectors`
entry point while initializing, and an eager import of `.connector` here would
re-enter the partially initialized module.
"""
