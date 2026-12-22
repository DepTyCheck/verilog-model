-- Seed: 17168435076512736919,413211961850910359

library ieee;
use ieee.std_logic_1164.all;

entity chjohygo is
  port (rturzrl : buffer std_logic; oxaqdz : out std_logic; ahvof : buffer real; jhf : linkage integer);
end chjohygo;

architecture cwny of chjohygo is
  
begin
  -- Single-driven assignments
  ahvof <= 16#C.92F#;
  
  -- Multi-driven assignments
  oxaqdz <= 'Z';
  oxaqdz <= 'X';
end cwny;

library ieee;
use ieee.std_logic_1164.all;

entity rur is
  port (cgdsimbgbi : buffer std_logic);
end rur;

architecture fleru of rur is
  signal mvejgpjl : integer;
  signal epjbgyved : real;
begin
  iibcpby : entity work.chjohygo
    port map (rturzrl => cgdsimbgbi, oxaqdz => cgdsimbgbi, ahvof => epjbgyved, jhf => mvejgpjl);
  
  -- Multi-driven assignments
  cgdsimbgbi <= 'X';
  cgdsimbgbi <= cgdsimbgbi;
end fleru;

library ieee;
use ieee.std_logic_1164.all;

entity krzp is
  port (ygujga : inout std_logic_vector(4 downto 1); rrmjvfxdwj : out time; g : buffer time);
end krzp;

library ieee;
use ieee.std_logic_1164.all;

architecture ixuhld of krzp is
  signal d : std_logic;
  signal fsnrq : integer;
  signal xmxpheulow : real;
  signal hyqftpk : std_logic;
  signal rz : std_logic;
begin
  lcgo : entity work.chjohygo
    port map (rturzrl => rz, oxaqdz => hyqftpk, ahvof => xmxpheulow, jhf => fsnrq);
  t : entity work.rur
    port map (cgdsimbgbi => d);
  
  -- Single-driven assignments
  rrmjvfxdwj <= rrmjvfxdwj;
  
  -- Multi-driven assignments
  ygujga <= "U-1U";
  hyqftpk <= '1';
  ygujga <= ygujga;
end ixuhld;



-- Seed after: 818342060910254608,413211961850910359
