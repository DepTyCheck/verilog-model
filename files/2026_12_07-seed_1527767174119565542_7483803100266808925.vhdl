-- Seed: 1527767174119565542,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity nknluvmr is
  port (gyu : out std_logic_vector(2 downto 1); bbqnnj : out std_logic_vector(2 downto 4));
end nknluvmr;

architecture lwc of nknluvmr is
  
begin
  -- Multi-driven assignments
  gyu <= ('W', 'L');
  gyu <= gyu;
  gyu <= ('U', 'L');
end lwc;

entity xcp is
  port (rrcuodrh : inout bit_vector(4 downto 4); zgr : in real; amnrxwaytx : linkage time);
end xcp;

library ieee;
use ieee.std_logic_1164.all;

architecture lu of xcp is
  signal kkpz : std_logic_vector(2 downto 4);
  signal oweq : std_logic_vector(2 downto 1);
  signal hwz : std_logic_vector(2 downto 4);
  signal wkclf : std_logic_vector(2 downto 1);
begin
  erlmrr : entity work.nknluvmr
    port map (gyu => wkclf, bbqnnj => hwz);
  nubjiptno : entity work.nknluvmr
    port map (gyu => wkclf, bbqnnj => hwz);
  rab : entity work.nknluvmr
    port map (gyu => oweq, bbqnnj => kkpz);
  
  -- Single-driven assignments
  rrcuodrh <= (others => '0');
end lu;



-- Seed after: 2890116605733559302,7483803100266808925
