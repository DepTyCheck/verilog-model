-- Seed: 11495816571611919365,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity cnyjynli is
  port (wtl : buffer std_logic_vector(4 to 4));
end cnyjynli;

architecture jtumk of cnyjynli is
  
begin
  -- Multi-driven assignments
  wtl <= wtl;
  wtl <= (others => 'H');
end jtumk;

entity ayvrhyuonu is
  port (fdigmgn : in integer);
end ayvrhyuonu;

library ieee;
use ieee.std_logic_1164.all;

architecture vt of ayvrhyuonu is
  signal c : std_logic_vector(4 to 4);
  signal zs : std_logic_vector(4 to 4);
  signal dl : std_logic_vector(4 to 4);
begin
  u : entity work.cnyjynli
    port map (wtl => dl);
  tbnd : entity work.cnyjynli
    port map (wtl => zs);
  vrzvst : entity work.cnyjynli
    port map (wtl => dl);
  xrdiweju : entity work.cnyjynli
    port map (wtl => c);
  
  -- Multi-driven assignments
  dl <= dl;
  zs <= (others => 'W');
end vt;



-- Seed after: 9608392432812959099,9127757137519758991
