-- Seed: 12533249143924336394,2091696136730620127

library ieee;
use ieee.std_logic_1164.all;

entity vansh is
  port (ysivlxxb : out real; cxstasl : linkage time; vqkhzltsu : out std_logic);
end vansh;

architecture ws of vansh is
  
begin
  -- Single-driven assignments
  ysivlxxb <= ysivlxxb;
  
  -- Multi-driven assignments
  vqkhzltsu <= '0';
  vqkhzltsu <= 'U';
end ws;

library ieee;
use ieee.std_logic_1164.all;

entity opzserrypu is
  port (krkmili : buffer std_logic_vector(0 downto 1); hyx : out std_logic);
end opzserrypu;

library ieee;
use ieee.std_logic_1164.all;

architecture bre of opzserrypu is
  signal drtj : std_logic;
  signal hfutbtimuh : time;
  signal rjftmxzlh : real;
begin
  ekoqwhxky : entity work.vansh
    port map (ysivlxxb => rjftmxzlh, cxstasl => hfutbtimuh, vqkhzltsu => drtj);
  
  -- Multi-driven assignments
  krkmili <= krkmili;
  drtj <= '0';
end bre;

library ieee;
use ieee.std_logic_1164.all;

entity kuaeydcla is
  port (vwe : out std_logic; inlaohghh : linkage time; wxyuaxqvwm : buffer integer);
end kuaeydcla;

library ieee;
use ieee.std_logic_1164.all;

architecture svu of kuaeydcla is
  signal cjgxlbprdp : std_logic_vector(0 downto 1);
  signal ycunasjkn : real;
begin
  m : entity work.vansh
    port map (ysivlxxb => ycunasjkn, cxstasl => inlaohghh, vqkhzltsu => vwe);
  e : entity work.opzserrypu
    port map (krkmili => cjgxlbprdp, hyx => vwe);
  
  -- Single-driven assignments
  wxyuaxqvwm <= wxyuaxqvwm;
  
  -- Multi-driven assignments
  vwe <= 'H';
  vwe <= 'L';
end svu;

entity jnkmika is
  port (d : buffer time);
end jnkmika;

library ieee;
use ieee.std_logic_1164.all;

architecture cbzxccxp of jnkmika is
  signal mvflkszakc : integer;
  signal tugnj : time;
  signal odysdum : std_logic;
begin
  bcymbv : entity work.kuaeydcla
    port map (vwe => odysdum, inlaohghh => tugnj, wxyuaxqvwm => mvflkszakc);
  
  -- Single-driven assignments
  d <= 8#6_1_3_0_5# us;
  
  -- Multi-driven assignments
  odysdum <= odysdum;
  odysdum <= odysdum;
end cbzxccxp;



-- Seed after: 2350301567835680076,2091696136730620127
