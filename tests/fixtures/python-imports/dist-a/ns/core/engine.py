"""The engine.

Example, not an import: from ns.extra.plugin import Plugin
"""
from __future__ import annotations

import os
import os.path
from typing import TYPE_CHECKING

from pydantic.fields import Field
from ns.extra.plugin import Plugin
from ns.extra import plugin, registry
from ns.extra import REGISTRY
from . import util
from . import VERSION
from .sub.leaf import Leaf
import ns.core.util as u
import ns.core.missing
import ns.nothing
from ... import above

if TYPE_CHECKING:
    from ns.core.types import Thing


def run():
    from ns.core.types import Thing
    return Thing, Plugin, plugin, registry, REGISTRY, util, VERSION, Leaf, u, Field, os


class Engine:
    def start(self):
        from ns.core import types
        return types
