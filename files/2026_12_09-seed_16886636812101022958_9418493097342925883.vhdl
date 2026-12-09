-- Seed: 16886636812101022958,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity afybf is
  port (pqzdinxbmh : out std_logic; c : in std_logic_vector(3 downto 3));
end afybf;

architecture synnoywwwk of afybf is
  
begin
  
end synnoywwwk;

entity ot is
  port (mit : out real);
end ot;

library ieee;
use ieee.std_logic_1164.all;

architecture rkighe of ot is
  signal rltr : std_logic_vector(3 downto 3);
  signal ueihmgeu : std_logic_vector(3 downto 3);
  signal xnu : std_logic_vector(3 downto 3);
  signal tndscjvis : std_logic;
begin
  c : entity work.afybf
    port map (pqzdinxbmh => tndscjvis, c => xnu);
  addnv : entity work.afybf
    port map (pqzdinxbmh => tndscjvis, c => ueihmgeu);
  dhxdbuu : entity work.afybf
    port map (pqzdinxbmh => tndscjvis, c => rltr);
  
  -- Single-driven assignments
  mit <= 8#6.211#;
  
  -- Multi-driven assignments
  tndscjvis <= tndscjvis;
end rkighe;



-- Seed after: 8937435337858639612,9418493097342925883
