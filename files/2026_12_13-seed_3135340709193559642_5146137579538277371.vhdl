-- Seed: 3135340709193559642,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity unq is
  port (qlob : linkage std_logic; trrjlkpswk : out std_logic_vector(0 downto 2); sr : in time; nyzmbh : out std_logic);
end unq;

architecture sblj of unq is
  
begin
  -- Multi-driven assignments
  nyzmbh <= 'H';
  nyzmbh <= 'L';
  nyzmbh <= nyzmbh;
end sblj;

entity ffxsgqpwjm is
  port (yo : out real; qnrdpvnd : buffer integer; tu : buffer integer);
end ffxsgqpwjm;

library ieee;
use ieee.std_logic_1164.all;

architecture jwsjz of ffxsgqpwjm is
  signal hwyaunzosa : std_logic;
  signal igfaphe : time;
  signal oxbkcfx : std_logic_vector(0 downto 2);
  signal dhidloe : std_logic;
begin
  mw : entity work.unq
    port map (qlob => dhidloe, trrjlkpswk => oxbkcfx, sr => igfaphe, nyzmbh => hwyaunzosa);
  
  -- Single-driven assignments
  tu <= tu;
  yo <= yo;
  qnrdpvnd <= tu;
  igfaphe <= 2#0.000# fs;
  
  -- Multi-driven assignments
  dhidloe <= dhidloe;
  hwyaunzosa <= 'H';
  oxbkcfx <= (others => '0');
  oxbkcfx <= (others => '0');
end jwsjz;

entity droyz is
  port (mtlc : linkage time_vector(4 to 0); xrntyibd : linkage boolean);
end droyz;

library ieee;
use ieee.std_logic_1164.all;

architecture tgzymfbzwq of droyz is
  signal rtleaz : time;
  signal y : std_logic_vector(0 downto 2);
  signal xxwqsqm : std_logic;
begin
  llm : entity work.unq
    port map (qlob => xxwqsqm, trrjlkpswk => y, sr => rtleaz, nyzmbh => xxwqsqm);
  
  -- Single-driven assignments
  rtleaz <= rtleaz;
  
  -- Multi-driven assignments
  xxwqsqm <= 'W';
  y <= (others => '0');
end tgzymfbzwq;

entity pazabtw is
  port (dyta : in integer);
end pazabtw;

library ieee;
use ieee.std_logic_1164.all;

architecture pqgsxw of pazabtw is
  signal qpdexxgiq : integer;
  signal ujftw : integer;
  signal ip : real;
  signal ncuoej : boolean;
  signal xrjvd : time_vector(4 to 0);
  signal doxexuxunf : std_logic;
  signal khqa : time;
  signal echkf : std_logic_vector(0 downto 2);
  signal nzkca : std_logic;
  signal tvcjahyt : boolean;
  signal ycwblhkpk : time_vector(4 to 0);
begin
  zmv : entity work.droyz
    port map (mtlc => ycwblhkpk, xrntyibd => tvcjahyt);
  wfddjwm : entity work.unq
    port map (qlob => nzkca, trrjlkpswk => echkf, sr => khqa, nyzmbh => doxexuxunf);
  qzzbvb : entity work.droyz
    port map (mtlc => xrjvd, xrntyibd => ncuoej);
  havatysu : entity work.ffxsgqpwjm
    port map (yo => ip, qnrdpvnd => ujftw, tu => qpdexxgiq);
end pqgsxw;



-- Seed after: 902710883484506015,5146137579538277371
