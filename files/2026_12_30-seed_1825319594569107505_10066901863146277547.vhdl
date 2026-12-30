-- Seed: 1825319594569107505,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity lkduqlik is
  port (udwciguz : in bit_vector(2 to 1); p : buffer std_logic; qp : buffer integer; wgwzckmkbq : inout real);
end lkduqlik;

architecture tiv of lkduqlik is
  
begin
  
end tiv;

entity lrkrua is
  port (eraksx : in bit; w : linkage integer);
end lrkrua;

library ieee;
use ieee.std_logic_1164.all;

architecture p of lrkrua is
  signal xliu : real;
  signal es : integer;
  signal yb : bit_vector(2 to 1);
  signal iu : real;
  signal kt : integer;
  signal y : real;
  signal r : integer;
  signal wenj : std_logic;
  signal ych : bit_vector(2 to 1);
begin
  z : entity work.lkduqlik
    port map (udwciguz => ych, p => wenj, qp => r, wgwzckmkbq => y);
  lvqffc : entity work.lkduqlik
    port map (udwciguz => ych, p => wenj, qp => kt, wgwzckmkbq => iu);
  lkhspl : entity work.lkduqlik
    port map (udwciguz => yb, p => wenj, qp => es, wgwzckmkbq => xliu);
  
  -- Single-driven assignments
  ych <= ych;
  yb <= (others => '0');
  
  -- Multi-driven assignments
  wenj <= 'H';
  wenj <= 'L';
end p;

entity zier is
  port (ku : linkage integer);
end zier;

library ieee;
use ieee.std_logic_1164.all;

architecture yemuxxux of zier is
  signal fdnjqxbo : real;
  signal vdcja : integer;
  signal o : std_logic;
  signal q : bit_vector(2 to 1);
begin
  rjqo : entity work.lkduqlik
    port map (udwciguz => q, p => o, qp => vdcja, wgwzckmkbq => fdnjqxbo);
  
  -- Single-driven assignments
  q <= (others => '0');
  
  -- Multi-driven assignments
  o <= 'H';
  o <= 'X';
  o <= 'L';
  o <= o;
end yemuxxux;



-- Seed after: 2513635165051304661,10066901863146277547
