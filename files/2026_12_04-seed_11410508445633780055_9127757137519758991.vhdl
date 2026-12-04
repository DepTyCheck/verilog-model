-- Seed: 11410508445633780055,9127757137519758991

entity vnnk is
  port (pifujihe : buffer boolean_vector(4 to 2));
end vnnk;

architecture rpk of vnnk is
  
begin
  -- Single-driven assignments
  pifujihe <= (others => TRUE);
end rpk;

entity vhd is
  port (ccju : linkage time; iijma : out integer);
end vhd;

architecture hrmrx of vhd is
  signal vebykv : boolean_vector(4 to 2);
  signal opiqvp : boolean_vector(4 to 2);
begin
  sridanufet : entity work.vnnk
    port map (pifujihe => opiqvp);
  ridgwjp : entity work.vnnk
    port map (pifujihe => vebykv);
  
  -- Single-driven assignments
  iijma <= 2#0_0_0_1_0#;
end hrmrx;

library ieee;
use ieee.std_logic_1164.all;

entity qavghmafug is
  port (wndgogawp : in std_logic_vector(3 downto 3); ob : in time; uafyvsjq : buffer integer);
end qavghmafug;

architecture ulynmn of qavghmafug is
  signal oktknjk : boolean_vector(4 to 2);
  signal wenwggjckl : boolean_vector(4 to 2);
begin
  mzq : entity work.vnnk
    port map (pifujihe => wenwggjckl);
  k : entity work.vnnk
    port map (pifujihe => oktknjk);
  
  -- Single-driven assignments
  uafyvsjq <= uafyvsjq;
end ulynmn;



-- Seed after: 4373742738641299801,9127757137519758991
