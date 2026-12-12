-- Seed: 2396126922054197854,17111002878717095789

entity rbfpzofm is
  port (t : linkage real; fcnb : in time; yf : in integer_vector(0 downto 4));
end rbfpzofm;

architecture h of rbfpzofm is
  
begin
  
end h;

library ieee;
use ieee.std_logic_1164.all;

entity baw is
  port (ezbn : inout std_logic; cimyi : out bit; vhkvi : buffer real; nf : out real);
end baw;

architecture tjil of baw is
  signal nqb : integer_vector(0 downto 4);
  signal his : time;
  signal jrwgrus : time;
  signal s : integer_vector(0 downto 4);
  signal bixe : time;
  signal soepytmgld : real;
begin
  zofh : entity work.rbfpzofm
    port map (t => soepytmgld, fcnb => bixe, yf => s);
  cscvi : entity work.rbfpzofm
    port map (t => nf, fcnb => jrwgrus, yf => s);
  frdc : entity work.rbfpzofm
    port map (t => vhkvi, fcnb => his, yf => nqb);
  
  -- Single-driven assignments
  cimyi <= cimyi;
  
  -- Multi-driven assignments
  ezbn <= ezbn;
end tjil;



-- Seed after: 12503765600696960157,17111002878717095789
