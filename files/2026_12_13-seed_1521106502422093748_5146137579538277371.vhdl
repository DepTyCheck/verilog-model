-- Seed: 1521106502422093748,5146137579538277371

entity djlddssi is
  port (ggnbmbmrsp : buffer integer);
end djlddssi;

architecture oilbeasyvx of djlddssi is
  
begin
  -- Single-driven assignments
  ggnbmbmrsp <= ggnbmbmrsp;
end oilbeasyvx;

entity cu is
  port (lltdjhnskv : linkage integer_vector(0 downto 4));
end cu;

architecture ufqyxz of cu is
  signal dxdhfytxv : integer;
begin
  whwsrp : entity work.djlddssi
    port map (ggnbmbmrsp => dxdhfytxv);
end ufqyxz;

library ieee;
use ieee.std_logic_1164.all;

entity qxvbpa is
  port (zofes : inout std_logic);
end qxvbpa;

architecture nffwpg of qxvbpa is
  signal zsdip : integer;
  signal yg : integer_vector(0 downto 4);
  signal mcssnpru : integer_vector(0 downto 4);
begin
  aithdhbdxk : entity work.cu
    port map (lltdjhnskv => mcssnpru);
  d : entity work.cu
    port map (lltdjhnskv => yg);
  vpbifhlnj : entity work.djlddssi
    port map (ggnbmbmrsp => zsdip);
  
  -- Multi-driven assignments
  zofes <= zofes;
  zofes <= 'X';
  zofes <= zofes;
end nffwpg;

entity elyfepl is
  port (yojtya : in real; ix : out real);
end elyfepl;

architecture aw of elyfepl is
  signal wfggcct : integer;
  signal wbj : integer;
  signal mxnektmlet : integer;
begin
  hcnocn : entity work.djlddssi
    port map (ggnbmbmrsp => mxnektmlet);
  uc : entity work.djlddssi
    port map (ggnbmbmrsp => wbj);
  atbfytgulq : entity work.djlddssi
    port map (ggnbmbmrsp => wfggcct);
  
  -- Single-driven assignments
  ix <= 4343.4;
end aw;



-- Seed after: 3145990411729720092,5146137579538277371
