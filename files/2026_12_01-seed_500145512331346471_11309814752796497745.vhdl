-- Seed: 500145512331346471,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity hib is
  port (xqopfgj : in std_logic_vector(3 to 0); b : out integer);
end hib;

architecture grgbl of hib is
  
begin
  -- Single-driven assignments
  b <= 134;
end grgbl;

entity nyedtjg is
  port (mnyylrad : buffer integer_vector(4 downto 4));
end nyedtjg;

library ieee;
use ieee.std_logic_1164.all;

architecture elnku of nyedtjg is
  signal ghk : integer;
  signal wiqls : std_logic_vector(3 to 0);
  signal qqfcfymupj : integer;
  signal vlfh : integer;
  signal n : std_logic_vector(3 to 0);
  signal yj : integer;
  signal huvqfq : std_logic_vector(3 to 0);
begin
  djn : entity work.hib
    port map (xqopfgj => huvqfq, b => yj);
  dgwzu : entity work.hib
    port map (xqopfgj => n, b => vlfh);
  ddpj : entity work.hib
    port map (xqopfgj => huvqfq, b => qqfcfymupj);
  ywkzcpwf : entity work.hib
    port map (xqopfgj => wiqls, b => ghk);
  
  -- Single-driven assignments
  mnyylrad <= (others => 3_0);
  
  -- Multi-driven assignments
  huvqfq <= huvqfq;
  n <= (others => '0');
  huvqfq <= (others => '0');
  wiqls <= n;
end elnku;

entity fmpesohsvm is
  port (po : inout bit; lbd : out integer);
end fmpesohsvm;

library ieee;
use ieee.std_logic_1164.all;

architecture jovf of fmpesohsvm is
  signal swbjeapef : integer_vector(4 downto 4);
  signal ov : integer;
  signal seu : integer;
  signal hqpbo : std_logic_vector(3 to 0);
  signal lqfnkrjrb : integer_vector(4 downto 4);
begin
  jyarxmi : entity work.nyedtjg
    port map (mnyylrad => lqfnkrjrb);
  itpdchck : entity work.hib
    port map (xqopfgj => hqpbo, b => seu);
  ecmnxoj : entity work.hib
    port map (xqopfgj => hqpbo, b => ov);
  vo : entity work.nyedtjg
    port map (mnyylrad => swbjeapef);
  
  -- Single-driven assignments
  po <= po;
  lbd <= lbd;
  
  -- Multi-driven assignments
  hqpbo <= "";
  hqpbo <= hqpbo;
  hqpbo <= "";
  hqpbo <= hqpbo;
end jovf;



-- Seed after: 2450174232433213449,11309814752796497745
