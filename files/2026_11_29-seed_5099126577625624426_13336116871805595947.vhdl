-- Seed: 5099126577625624426,13336116871805595947

entity srygj is
  port (wksvrwx : buffer bit_vector(2 to 3));
end srygj;

architecture vpcrfuwbf of srygj is
  
begin
  
end vpcrfuwbf;

entity p is
  port (bkx : linkage time);
end p;

architecture gfjo of p is
  signal mrr : bit_vector(2 to 3);
begin
  x : entity work.srygj
    port map (wksvrwx => mrr);
end gfjo;

library ieee;
use ieee.std_logic_1164.all;

entity klytpudel is
  port (pyqe : linkage std_logic_vector(2 downto 0); nxlpveuvky : buffer severity_level);
end klytpudel;

architecture iwpcra of klytpudel is
  signal iak : time;
  signal ulspu : bit_vector(2 to 3);
  signal shbxmp : bit_vector(2 to 3);
  signal xjqyrbgo : bit_vector(2 to 3);
begin
  voveg : entity work.srygj
    port map (wksvrwx => xjqyrbgo);
  hlfs : entity work.srygj
    port map (wksvrwx => shbxmp);
  pakuzkq : entity work.srygj
    port map (wksvrwx => ulspu);
  zhqr : entity work.p
    port map (bkx => iak);
  
  -- Single-driven assignments
  nxlpveuvky <= NOTE;
end iwpcra;



-- Seed after: 13687134050312675840,13336116871805595947
