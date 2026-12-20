-- Seed: 17632861073015815752,14388069477362555709

library ieee;
use ieee.std_logic_1164.all;

entity m is
  port (h : out std_logic_vector(0 downto 4));
end m;

architecture slvm of m is
  
begin
  -- Multi-driven assignments
  h <= "";
  h <= (others => '0');
end slvm;

library ieee;
use ieee.std_logic_1164.all;

entity y is
  port (ssukdkpz : out std_logic; glebol : in integer);
end y;

library ieee;
use ieee.std_logic_1164.all;

architecture eg of y is
  signal hsufl : std_logic_vector(0 downto 4);
begin
  uoqutq : entity work.m
    port map (h => hsufl);
end eg;



-- Seed after: 7350224523527070998,14388069477362555709
