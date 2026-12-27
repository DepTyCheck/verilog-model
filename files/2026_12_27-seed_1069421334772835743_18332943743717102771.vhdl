-- Seed: 1069421334772835743,18332943743717102771

library ieee;
use ieee.std_logic_1164.all;

entity edzdq is
  port (iqiuy : linkage string(5 to 2); hdlir : in std_logic);
end edzdq;

architecture gpkywedgbb of edzdq is
  
begin
  
end gpkywedgbb;

library ieee;
use ieee.std_logic_1164.all;

entity rtafy is
  port (hvrliikb : inout std_logic);
end rtafy;

library ieee;
use ieee.std_logic_1164.all;

architecture ohhvpivilw of rtafy is
  signal ums : string(5 to 2);
  signal bw : std_logic;
  signal mkinx : string(5 to 2);
  signal djadpdya : std_logic;
  signal wlbld : string(5 to 2);
  signal clgckdrprs : string(5 to 2);
begin
  ghnpo : entity work.edzdq
    port map (iqiuy => clgckdrprs, hdlir => hvrliikb);
  kacas : entity work.edzdq
    port map (iqiuy => wlbld, hdlir => djadpdya);
  wplj : entity work.edzdq
    port map (iqiuy => mkinx, hdlir => bw);
  xutwtnlfc : entity work.edzdq
    port map (iqiuy => ums, hdlir => hvrliikb);
  
  -- Multi-driven assignments
  hvrliikb <= hvrliikb;
  hvrliikb <= hvrliikb;
  bw <= hvrliikb;
  djadpdya <= '1';
end ohhvpivilw;

library ieee;
use ieee.std_logic_1164.all;

entity wt is
  port (frrro : inout time; l : out std_logic; uodtecz : buffer std_logic; ttfiqfvacq : out integer);
end wt;

library ieee;
use ieee.std_logic_1164.all;

architecture gmaaozzppe of wt is
  signal vcwho : std_logic;
  signal qsttl : string(5 to 2);
  signal bgkhlk : std_logic;
  signal a : string(5 to 2);
  signal sfdouldas : string(5 to 2);
begin
  jnqyv : entity work.edzdq
    port map (iqiuy => sfdouldas, hdlir => l);
  n : entity work.edzdq
    port map (iqiuy => a, hdlir => bgkhlk);
  qvspou : entity work.edzdq
    port map (iqiuy => qsttl, hdlir => vcwho);
  ogwmjbmul : entity work.rtafy
    port map (hvrliikb => uodtecz);
  
  -- Single-driven assignments
  ttfiqfvacq <= ttfiqfvacq;
  frrro <= 3_3_2_2_0 ms;
  
  -- Multi-driven assignments
  l <= '0';
end gmaaozzppe;



-- Seed after: 6849598611351826544,18332943743717102771
