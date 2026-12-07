module Pkg where

import Beta (b)
import splice Alpha (a)
import quote Beta (c)
import Alpha (a)
import splice qualified Beta as B
import {-# SOURCE #-} quote Alpha (d)
import Beta splice (e)

x :: Int
x = 1
