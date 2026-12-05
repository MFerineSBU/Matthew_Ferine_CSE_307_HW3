"""CSE 307 -- Assignment III, Part 3: Lazy Objects in Python

Name:
SBU ID:

Replace every stub with a working implementation. You may add helper
methods and attributes, but do NOT rename, remove, or change the signature
of anything declared here.

Run (Python 3.10+, standard library only):  python3 lazy.py
"""

from typing import Any, Callable


class LazyValue:
    """A deferred, cached computation: the Python analog of OCaml's
    `lazy expr` and `Lazy.force`."""

    def __init__(self, thunk: Callable[[], Any]) -> None:
        """Store the zero-argument callable `thunk`; do NOT call it yet."""
        raise NotImplementedError

    def force(self) -> Any:
        """Call the thunk on the first invocation and cache the result;
        return the cached value on every later call. The thunk must never
        execute more than once."""
        raise NotImplementedError

    def is_evaluated(self) -> bool:
        """True if this value has already been forced, False otherwise."""
        raise NotImplementedError

    def map(self, f: Callable[[Any], Any]) -> "LazyValue":
        """Return a new LazyValue that, when forced, applies f to the result
        of forcing self. The new thunk must be a closure capturing self and f."""
        raise NotImplementedError


if __name__ == "__main__":
    # TODO (optional): your own tests here
    pass