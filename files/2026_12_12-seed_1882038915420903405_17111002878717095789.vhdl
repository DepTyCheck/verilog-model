-- Seed: 1882038915420903405,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity qaln is
  port (nshiav : linkage std_logic);
end qaln;

architecture xirjys of qaln is
  
begin
  
end xirjys;

library ieee;
use ieee.std_logic_1164.all;

entity fivqjpeju is
  port (iyinb : out integer_vector(2 to 0); zyifclsf : out time; pnhcmehj : inout integer; p : out std_logic);
end fivqjpeju;

library ieee;
use ieee.std_logic_1164.all;

architecture emgchxhx of fivqjpeju is
  signal awmxxqp : std_logic;
begin
  lcvxg : entity work.qaln
    port map (nshiav => p);
  iahefuifi : entity work.qaln
    port map (nshiav => p);
  rl : entity work.qaln
    port map (nshiav => awmxxqp);
  kueptxm : entity work.qaln
    port map (nshiav => p);
  
  -- Multi-driven assignments
  awmxxqp <= p;
  p <= 'L';
  p <= p;
  p <= p;
end emgchxhx;



-- Seed after: 2234883658421368410,17111002878717095789
