-- Seed: 1938647041856641052,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity cfva is
  port (grayssq : out std_logic_vector(0 downto 3); j : linkage integer_vector(1 downto 0); xgllykt : linkage time);
end cfva;

architecture z of cfva is
  
begin
  
end z;

entity f is
  port (srzl : inout time_vector(4 to 0); fcacufzbpt : out boolean; wrhg : in real_vector(3 downto 4));
end f;

library ieee;
use ieee.std_logic_1164.all;

architecture izqojbseli of f is
  signal x : time;
  signal zefejtt : integer_vector(1 downto 0);
  signal rzrzuvbd : std_logic_vector(0 downto 3);
  signal lrdjbj : time;
  signal qfjk : integer_vector(1 downto 0);
  signal cqloyat : std_logic_vector(0 downto 3);
begin
  thnejao : entity work.cfva
    port map (grayssq => cqloyat, j => qfjk, xgllykt => lrdjbj);
  xx : entity work.cfva
    port map (grayssq => rzrzuvbd, j => zefejtt, xgllykt => x);
  
  -- Single-driven assignments
  srzl <= (others => 0 ns);
  fcacufzbpt <= FALSE;
end izqojbseli;



-- Seed after: 11336819554172269176,10066901863146277547
