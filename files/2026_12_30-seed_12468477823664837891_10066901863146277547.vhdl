-- Seed: 12468477823664837891,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity pvddml is
  port (lj : inout time; dywo : out real; kkgqoe : out std_logic; xnj : buffer severity_level);
end pvddml;

architecture qdur of pvddml is
  
begin
  -- Single-driven assignments
  dywo <= dywo;
  lj <= 2#1011.1000# ms;
  xnj <= ERROR;
  
  -- Multi-driven assignments
  kkgqoe <= kkgqoe;
end qdur;

library ieee;
use ieee.std_logic_1164.all;

entity ail is
  port (pii : inout std_logic_vector(4 to 0); xmtlt : inout time; bzsuasn : out real; pqa : out real);
end ail;

library ieee;
use ieee.std_logic_1164.all;

architecture gtklhevj of ail is
  signal sqiphoy : severity_level;
  signal yedqphx : std_logic;
  signal ffvrp : severity_level;
  signal albtu : std_logic;
  signal ygkdwik : time;
  signal magpsb : severity_level;
  signal uyykav : real;
  signal sdyplkh : time;
  signal xhbq : severity_level;
  signal xpu : std_logic;
  signal tdrij : real;
  signal inhscviqn : time;
begin
  dvwqoo : entity work.pvddml
    port map (lj => inhscviqn, dywo => tdrij, kkgqoe => xpu, xnj => xhbq);
  f : entity work.pvddml
    port map (lj => sdyplkh, dywo => uyykav, kkgqoe => xpu, xnj => magpsb);
  fffieay : entity work.pvddml
    port map (lj => ygkdwik, dywo => pqa, kkgqoe => albtu, xnj => ffvrp);
  neqeejvztd : entity work.pvddml
    port map (lj => xmtlt, dywo => bzsuasn, kkgqoe => yedqphx, xnj => sqiphoy);
  
  -- Multi-driven assignments
  albtu <= xpu;
  pii <= pii;
  pii <= pii;
  xpu <= xpu;
end gtklhevj;



-- Seed after: 2479874955131580969,10066901863146277547
