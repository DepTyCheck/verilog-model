-- Seed: 9670058581955869808,4483133019030050441

library ieee;
use ieee.std_logic_1164.all;

entity qvukp is
  port (u : in std_logic; v : buffer real; nlybukkll : buffer time);
end qvukp;

architecture g of qvukp is
  
begin
  -- Single-driven assignments
  nlybukkll <= 4_1_1.04 us;
  v <= 3.4;
end g;

library ieee;
use ieee.std_logic_1164.all;

entity pziokbhmea is
  port (kujmjg : buffer std_logic_vector(1 downto 3); kh : out std_logic_vector(4 to 3); ohe : out std_logic);
end pziokbhmea;

library ieee;
use ieee.std_logic_1164.all;

architecture cbhxo of pziokbhmea is
  signal mdel : time;
  signal mjkj : real;
  signal u : std_logic;
  signal ogwugrmyz : time;
  signal keapw : real;
  signal lumtcwpv : std_logic;
  signal d : time;
  signal m : real;
  signal uvsjjbv : std_logic;
  signal zinqaizs : time;
  signal ij : real;
begin
  aam : entity work.qvukp
    port map (u => ohe, v => ij, nlybukkll => zinqaizs);
  ekq : entity work.qvukp
    port map (u => uvsjjbv, v => m, nlybukkll => d);
  c : entity work.qvukp
    port map (u => lumtcwpv, v => keapw, nlybukkll => ogwugrmyz);
  cf : entity work.qvukp
    port map (u => u, v => mjkj, nlybukkll => mdel);
  
  -- Multi-driven assignments
  kh <= "";
  u <= ohe;
end cbhxo;



-- Seed after: 3959274455618024226,4483133019030050441
