-- Seed: 16806332934302079797,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity wpm is
  port (sciot : inout std_logic; jkx : linkage real; kmdibmfhmo : linkage std_logic_vector(1 to 2));
end wpm;

architecture jstbfsxnd of wpm is
  
begin
  -- Multi-driven assignments
  sciot <= '1';
  sciot <= 'Z';
  sciot <= 'L';
  sciot <= 'W';
end jstbfsxnd;

library ieee;
use ieee.std_logic_1164.all;

entity gwrmka is
  port (cqrk : inout std_logic; hh : linkage integer);
end gwrmka;

architecture ed of gwrmka is
  
begin
  -- Multi-driven assignments
  cqrk <= 'U';
  cqrk <= 'H';
  cqrk <= cqrk;
  cqrk <= cqrk;
end ed;

library ieee;
use ieee.std_logic_1164.all;

entity msym is
  port (r : inout real; acmqk : inout time_vector(2 downto 2); fwxea : in std_logic);
end msym;

library ieee;
use ieee.std_logic_1164.all;

architecture azhxwh of msym is
  signal gncjuoosi : std_logic;
  signal xhhqhqirh : std_logic_vector(1 to 2);
  signal whj : real;
  signal sqhfjin : std_logic;
begin
  jqjcrax : entity work.wpm
    port map (sciot => sqhfjin, jkx => whj, kmdibmfhmo => xhhqhqirh);
  fw : entity work.wpm
    port map (sciot => gncjuoosi, jkx => r, kmdibmfhmo => xhhqhqirh);
  
  -- Single-driven assignments
  acmqk <= (others => 16#2.A0# ms);
end azhxwh;



-- Seed after: 6612849477307344489,9127757137519758991
