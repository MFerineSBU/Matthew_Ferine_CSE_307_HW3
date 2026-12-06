"""CSE 307 -- Assignment III, Part 3: Lazy Objects in Python

Name: Matthew Ferine
SBU ID: 116961912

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
        self.thunk = thunk #initialize thunk, value, and if it is forced or not
        self.value = None
        self.forced = False

    def force(self) -> Any:
        """Call the thunk on the first invocation and cache the result;
        return the cached value on every later call. The thunk must never
        execute more than once."""
        if not self.forced: #If it is not evaluated yet
            self.value = self.thunk() #store the resulting value
            self.forced = True #change it having been evaluated
            self.thunk = None #Will not be executed again
        return self.value

    def is_evaluated(self) -> bool: 
        """True if this value has already been forced, False otherwise."""
        if self.forced: #If evaluated/force was called return true
            return True
        else: 
            return False  #otherwise return false 

    def map(self, f: Callable[[Any], Any]) -> "LazyValue":
        """Return a new LazyValue that, when forced, applies f to the result
        of forcing self. The new thunk must be a closure capturing self and f."""
        return LazyValue(lambda: f(self.force())) #Return LazyValue, if forced, apply f to the result of said forcing

if __name__ == "__main__":
    lv = LazyValue(lambda: print("works") or 5)
    print(lv.is_evaluated())  # False
    print(lv.force())         # Prints works then 5
    print(lv.force())         # 5 
    print(lv.is_evaluated())  # True

    doubled = LazyValue(lambda: 4).map(lambda x: x * 2)
    print(doubled.force())    # 8