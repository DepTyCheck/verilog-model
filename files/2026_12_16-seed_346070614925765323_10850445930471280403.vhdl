-- Seed: 346070614925765323,10850445930471280403

library ieee;
use ieee.std_logic_1164.all;

entity pukk is
  port (zhmjabtsa : linkage std_logic_vector(0 to 4); jrfs : in real_vector(2 to 1));
end pukk;

architecture xjxc of pukk is
  
begin
  
end xjxc;

entity vcdum is
  port (gwvawg : buffer integer; ukh : in time);
end vcdum;

library ieee;
use ieee.std_logic_1164.all;

architecture dtqnqfgom of vcdum is
  signal rifb : std_logic_vector(0 to 4);
  signal pxeq : real_vector(2 to 1);
  signal vtqafpbu : real_vector(2 to 1);
  signal jh : std_logic_vector(0 to 4);
begin
  ftrfi : entity work.pukk
    port map (zhmjabtsa => jh, jrfs => vtqafpbu);
  st : entity work.pukk
    port map (zhmjabtsa => jh, jrfs => pxeq);
  aztrqmzies : entity work.pukk
    port map (zhmjabtsa => rifb, jrfs => vtqafpbu);
  htcn : entity work.pukk
    port map (zhmjabtsa => rifb, jrfs => vtqafpbu);
  
  -- Single-driven assignments
  gwvawg <= gwvawg;
  pxeq <= (others => 0.0);
  vtqafpbu <= vtqafpbu;
end dtqnqfgom;



-- Seed after: 1697254018995157876,10850445930471280403
