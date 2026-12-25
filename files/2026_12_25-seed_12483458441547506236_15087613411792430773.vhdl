-- Seed: 12483458441547506236,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity d is
  port (yw : inout std_logic_vector(2 downto 3); sgrmidx : in bit; jepklc : buffer std_logic_vector(3 downto 2); xo : inout std_logic_vector(4 to 3));
end d;

architecture kk of d is
  
begin
  -- Multi-driven assignments
  yw <= xo;
end kk;

entity uavbknik is
  port (b : out time);
end uavbknik;

library ieee;
use ieee.std_logic_1164.all;

architecture xvhoyfl of uavbknik is
  signal dlfhqvpb : std_logic_vector(4 to 3);
  signal ktus : bit;
  signal g : std_logic_vector(3 downto 2);
  signal ifrvxmtjrd : bit;
  signal m : std_logic_vector(2 downto 3);
begin
  iwf : entity work.d
    port map (yw => m, sgrmidx => ifrvxmtjrd, jepklc => g, xo => m);
  dj : entity work.d
    port map (yw => m, sgrmidx => ktus, jepklc => g, xo => m);
  wvunxv : entity work.d
    port map (yw => m, sgrmidx => ktus, jepklc => g, xo => dlfhqvpb);
  
  -- Single-driven assignments
  b <= 16#9_B.0E518# ms;
  
  -- Multi-driven assignments
  m <= (others => '0');
  dlfhqvpb <= "";
  m <= m;
  dlfhqvpb <= m;
end xvhoyfl;



-- Seed after: 13381187099463281464,15087613411792430773
