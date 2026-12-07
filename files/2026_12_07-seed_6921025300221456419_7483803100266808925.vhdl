-- Seed: 6921025300221456419,7483803100266808925

entity ppua is
  port (ragamickf : out integer; prdjxzehcl : buffer integer; kxcaocylnx : buffer time; zfumxnw : buffer real_vector(4 downto 3));
end ppua;

architecture wqmkllm of ppua is
  
begin
  -- Single-driven assignments
  prdjxzehcl <= ragamickf;
  zfumxnw <= (2#1_1_1.1_1_0#, 16#84.D608#);
end wqmkllm;

library ieee;
use ieee.std_logic_1164.all;

entity bv is
  port (bvhkaoo : buffer std_logic_vector(1 downto 3));
end bv;

architecture amgbwihve of bv is
  signal bl : real_vector(4 downto 3);
  signal mtvt : time;
  signal wna : integer;
  signal unncwepvc : integer;
  signal uug : real_vector(4 downto 3);
  signal vqokmatrp : time;
  signal yon : integer;
  signal b : integer;
  signal mt : real_vector(4 downto 3);
  signal kbjdhzoj : time;
  signal cqizw : integer;
  signal wqwgskal : integer;
begin
  yxsi : entity work.ppua
    port map (ragamickf => wqwgskal, prdjxzehcl => cqizw, kxcaocylnx => kbjdhzoj, zfumxnw => mt);
  edwdpqxl : entity work.ppua
    port map (ragamickf => b, prdjxzehcl => yon, kxcaocylnx => vqokmatrp, zfumxnw => uug);
  xlw : entity work.ppua
    port map (ragamickf => unncwepvc, prdjxzehcl => wna, kxcaocylnx => mtvt, zfumxnw => bl);
  
  -- Multi-driven assignments
  bvhkaoo <= bvhkaoo;
  bvhkaoo <= (others => '0');
  bvhkaoo <= (others => '0');
  bvhkaoo <= (others => '0');
end amgbwihve;



-- Seed after: 15939545151295404171,7483803100266808925
