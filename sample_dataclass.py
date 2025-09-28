from dataclasses import dataclass
from typing import Any

@dataclass
class Student:
    name: str
    id: int

class Maybe[a]:
    pass

@dataclass
class Just[a](Maybe[a]):
    value: a

@dataclass
class Nothing(Maybe[Any]):
    pass



def safe_divide(x: int, y: int) -> Maybe[int]:
    if y == 0:
        return Nothing()
    return Just(x // y)

z: Maybe[int] = safe_divide(10, 0)

match z:
    case Just(value):
        print(value + 1)
    case Nothing():
        print("something bad happened (divide by zero)")

