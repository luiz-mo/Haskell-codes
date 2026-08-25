module MediaPond where
media :: Float->Float->Float->Float->Float->Float->Float
media a x b y c z = (a*x + b*y + c*z)/(x+y+z)
