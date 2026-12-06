-- Seed: 6958418695098769264,15332573895350793837

library ieee;
use ieee.std_logic_1164.all;

entity w is
  port (hatqg : buffer std_logic; urnbrbvru : buffer integer; rybfitnkza : inout real);
end w;

architecture oulbjzj of w is
  
begin
  -- Single-driven assignments
  rybfitnkza <= rybfitnkza;
  
  -- Multi-driven assignments
  hatqg <= 'W';
  hatqg <= 'U';
end oulbjzj;

library ieee;
use ieee.std_logic_1164.all;

entity onqksu is
  port (wq : buffer real; nkk : out real; itj : buffer std_logic);
end onqksu;

library ieee;
use ieee.std_logic_1164.all;

architecture coymc of onqksu is
  signal pwvnc : integer;
  signal xxg : std_logic;
  signal grumh : real;
  signal cnm : integer;
  signal nxe : real;
  signal zqpn : integer;
begin
  fbornswb : entity work.w
    port map (hatqg => itj, urnbrbvru => zqpn, rybfitnkza => nxe);
  ojmrqqud : entity work.w
    port map (hatqg => itj, urnbrbvru => cnm, rybfitnkza => grumh);
  pcewyhmfnl : entity work.w
    port map (hatqg => xxg, urnbrbvru => pwvnc, rybfitnkza => nkk);
  
  -- Multi-driven assignments
  itj <= '1';
end coymc;



-- Seed after: 8329710816375148730,15332573895350793837
