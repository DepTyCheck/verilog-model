-- Seed: 12903467826164653109,9127757137519758991

library ieee;
use ieee.std_logic_1164.all;

entity gwwgu is
  port (kihpdymxd : linkage std_logic; ekmekufqv : in bit_vector(3 downto 3));
end gwwgu;

architecture qjy of gwwgu is
  
begin
  
end qjy;

entity p is
  port (fyozchc : inout boolean);
end p;

library ieee;
use ieee.std_logic_1164.all;

architecture deojhjzuci of p is
  signal wbabsptr : bit_vector(3 downto 3);
  signal canm : bit_vector(3 downto 3);
  signal ibyqiurv : std_logic;
begin
  trvblnvza : entity work.gwwgu
    port map (kihpdymxd => ibyqiurv, ekmekufqv => canm);
  ktk : entity work.gwwgu
    port map (kihpdymxd => ibyqiurv, ekmekufqv => wbabsptr);
  
  -- Single-driven assignments
  canm <= (others => '1');
  wbabsptr <= canm;
  fyozchc <= fyozchc;
end deojhjzuci;



-- Seed after: 5936017098659113505,9127757137519758991
