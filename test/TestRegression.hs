-- This file is part of purebred
-- Copyright (C) 2026 Purebred contributors
--
-- purebred is free software: you can redistribute it and/or modify
-- it under the terms of the GNU Affero General Public License as published by
-- the Free Software Foundation, either version 3 of the License, or
-- (at your option) any later version.
--
-- purebred is distributed in the hope that it will be useful,
-- but WITHOUT ANY WARRANTY; without even the implied warranty of
-- MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
-- GNU Affero General Public License for more details.
--
-- You should have received a copy of the GNU Affero General Public License
-- along with this program.  If not, see <http://www.gnu.org/licenses/>.

{- |

Regression tests for bugs that depend on real concurrency or on a real
notmuch database.  They need the threaded RTS with several capabilities
and the @notmuch@ executable on the PATH, and a failure may abort the
whole process, so they are kept apart from the unit tests.

-}
import Test.Tasty (defaultMain, testGroup)

import qualified Regression.Storage

main :: IO ()
main = defaultMain $ testGroup "regression tests"
  [ Regression.Storage.tests
  ]
