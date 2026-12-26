-- Seed: 980503820849709082,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity rjid is
  port (saplunbdfz : buffer std_logic);
end rjid;

architecture w of rjid is
  
begin
  -- Multi-driven assignments
  saplunbdfz <= 'U';
  saplunbdfz <= saplunbdfz;
end w;

library ieee;
use ieee.std_logic_1164.all;

entity uzmppvgjgb is
  port (iov : out std_logic_vector(4 to 2); ncimkeope : linkage integer);
end uzmppvgjgb;

library ieee;
use ieee.std_logic_1164.all;

architecture tyqw of uzmppvgjgb is
  signal agp : std_logic;
  signal xmnk : std_logic;
begin
  xmdvwjryb : entity work.rjid
    port map (saplunbdfz => xmnk);
  yg : entity work.rjid
    port map (saplunbdfz => agp);
  
  -- Multi-driven assignments
  iov <= iov;
  xmnk <= xmnk;
end tyqw;

library ieee;
use ieee.std_logic_1164.all;

entity cuvbxh is
  port (mms : inout std_logic_vector(3 downto 0); k : out std_logic_vector(4 downto 4));
end cuvbxh;

architecture fllzdavp of cuvbxh is
  
begin
  
end fllzdavp;

library ieee;
use ieee.std_logic_1164.all;

entity x is
  port (yuxtwfe : linkage integer; p : out std_logic);
end x;

library ieee;
use ieee.std_logic_1164.all;

architecture hpl of x is
  signal upckokletd : std_logic_vector(4 downto 4);
  signal wb : std_logic_vector(3 downto 0);
  signal zzfwbus : std_logic_vector(4 to 2);
  signal yagejgos : std_logic;
begin
  zwahbflp : entity work.rjid
    port map (saplunbdfz => p);
  axrlzriy : entity work.rjid
    port map (saplunbdfz => yagejgos);
  r : entity work.uzmppvgjgb
    port map (iov => zzfwbus, ncimkeope => yuxtwfe);
  ijozapsxdj : entity work.cuvbxh
    port map (mms => wb, k => upckokletd);
end hpl;



-- Seed after: 15199756889667472866,4483133019030050441
