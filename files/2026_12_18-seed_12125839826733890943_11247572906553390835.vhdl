-- Seed: 12125839826733890943,11247572906553390835

entity uo is
  port (wmtguuu : inout time; kuxnfqg : in integer);
end uo;

architecture iuqde of uo is
  
begin
  -- Single-driven assignments
  wmtguuu <= wmtguuu;
end iuqde;

library ieee;
use ieee.std_logic_1164.all;

entity aumhf is
  port (heqluqu : buffer std_logic_vector(1 downto 1); rewbqxvdxn : inout time);
end aumhf;

architecture da of aumhf is
  signal fdjycj : integer;
  signal bcq : integer;
  signal oqftqaz : time;
begin
  u : entity work.uo
    port map (wmtguuu => oqftqaz, kuxnfqg => bcq);
  fsmfsfjxi : entity work.uo
    port map (wmtguuu => rewbqxvdxn, kuxnfqg => fdjycj);
  
  -- Single-driven assignments
  fdjycj <= 0_2_4_1_4;
  bcq <= 2_3;
  
  -- Multi-driven assignments
  heqluqu <= "X";
  heqluqu <= (others => '0');
end da;



-- Seed after: 16370535231428418510,11247572906553390835
