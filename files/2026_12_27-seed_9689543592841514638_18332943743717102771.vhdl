-- Seed: 9689543592841514638,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity dy is
  port (dbrgwkmh : inout std_logic);
end dy;

architecture au of dy is
  
begin
  -- Multi-driven assignments
  dbrgwkmh <= 'L';
  dbrgwkmh <= dbrgwkmh;
  dbrgwkmh <= dbrgwkmh;
  dbrgwkmh <= dbrgwkmh;
end au;

library ieee;
use ieee.std_logic_1164.all;

entity ecgrhwox is
  port (gburjslbv : out time_vector(0 to 3); xxlzgdp : out real; eodck : inout std_logic; mofxwz : linkage std_logic);
end ecgrhwox;

library ieee;
use ieee.std_logic_1164.all;

architecture mlj of ecgrhwox is
  signal qigr : std_logic;
  signal rlakncdzae : std_logic;
begin
  gjcrq : entity work.dy
    port map (dbrgwkmh => rlakncdzae);
  xnpxh : entity work.dy
    port map (dbrgwkmh => qigr);
end mlj;

library ieee;
use ieee.std_logic_1164.all;

entity opwczvta is
  port (xyinqewa : in bit; ogwyawhduv : out real; vb : out std_logic_vector(4 to 2); mkos : out character);
end opwczvta;

library ieee;
use ieee.std_logic_1164.all;

architecture iwgp of opwczvta is
  signal pegel : std_logic;
  signal kpumhoh : std_logic;
  signal lgea : std_logic;
  signal lehwtmf : real;
  signal ahaqxl : time_vector(0 to 3);
  signal mgl : std_logic;
  signal muwyl : std_logic;
  signal lg : std_logic;
  signal tvs : time_vector(0 to 3);
begin
  bfomx : entity work.ecgrhwox
    port map (gburjslbv => tvs, xxlzgdp => ogwyawhduv, eodck => lg, mofxwz => muwyl);
  yauus : entity work.dy
    port map (dbrgwkmh => mgl);
  e : entity work.ecgrhwox
    port map (gburjslbv => ahaqxl, xxlzgdp => lehwtmf, eodck => lgea, mofxwz => kpumhoh);
  xwfwjgyse : entity work.dy
    port map (dbrgwkmh => pegel);
  
  -- Single-driven assignments
  mkos <= mkos;
  
  -- Multi-driven assignments
  lgea <= lg;
  kpumhoh <= lgea;
  lg <= 'W';
  kpumhoh <= 'U';
end iwgp;

library ieee;
use ieee.std_logic_1164.all;

entity waoieqffu is
  port (zeen : out integer_vector(2 downto 1); fzpfpx : linkage character; nhssjuyb : inout integer; gpszkjygm : inout std_logic_vector(3 downto 4));
end waoieqffu;

library ieee;
use ieee.std_logic_1164.all;

architecture pxh of waoieqffu is
  signal bejvhywx : std_logic;
  signal apnctvuip : character;
  signal vhahpvctbi : real;
  signal qzvsbks : bit;
begin
  rfbnzpfod : entity work.opwczvta
    port map (xyinqewa => qzvsbks, ogwyawhduv => vhahpvctbi, vb => gpszkjygm, mkos => apnctvuip);
  mhtyuwbl : entity work.dy
    port map (dbrgwkmh => bejvhywx);
  bllueb : entity work.dy
    port map (dbrgwkmh => bejvhywx);
  
  -- Single-driven assignments
  zeen <= zeen;
  
  -- Multi-driven assignments
  gpszkjygm <= gpszkjygm;
  gpszkjygm <= gpszkjygm;
  gpszkjygm <= (others => '0');
  bejvhywx <= bejvhywx;
end pxh;



-- Seed after: 17968511983373072087,18332943743717102771
