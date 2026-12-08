-- Seed: 565643269424190808,5375405236294463907

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (uw : in real; d : out std_logic; vqco : in integer_vector(1 to 4));
end q;

architecture tjf of q is
  
begin
  -- Multi-driven assignments
  d <= d;
end tjf;

library ieee;
use ieee.std_logic_1164.all;

entity rtbth is
  port (vinrtsdmsq : linkage integer; jov : out std_logic; em : in time);
end rtbth;

library ieee;
use ieee.std_logic_1164.all;

architecture pengxqhb of rtbth is
  signal yogmylrnl : integer_vector(1 to 4);
  signal y : integer_vector(1 to 4);
  signal vpdxlp : real;
  signal ejwijc : std_logic;
  signal pwilxijqk : integer_vector(1 to 4);
  signal hqbgfy : std_logic;
  signal xwrf : real;
begin
  hicyvtb : entity work.q
    port map (uw => xwrf, d => hqbgfy, vqco => pwilxijqk);
  utmpvezew : entity work.q
    port map (uw => xwrf, d => ejwijc, vqco => pwilxijqk);
  naqcii : entity work.q
    port map (uw => vpdxlp, d => jov, vqco => y);
  wdglsvujwk : entity work.q
    port map (uw => vpdxlp, d => ejwijc, vqco => yogmylrnl);
  
  -- Single-driven assignments
  xwrf <= xwrf;
  vpdxlp <= xwrf;
  pwilxijqk <= pwilxijqk;
end pengxqhb;

library ieee;
use ieee.std_logic_1164.all;

entity nh is
  port (jayvhk : in time; ctgfizfpm : in time; sl : out std_logic_vector(1 downto 1); tou : in real);
end nh;

library ieee;
use ieee.std_logic_1164.all;

architecture mjesiksggx of nh is
  signal tzkgxqx : integer_vector(1 to 4);
  signal bgkhebi : std_logic;
begin
  tjfsznvxp : entity work.q
    port map (uw => tou, d => bgkhebi, vqco => tzkgxqx);
  
  -- Single-driven assignments
  tzkgxqx <= (2#0_1_0_0_1#, 2#001#, 1_4_0_2, 8#0#);
  
  -- Multi-driven assignments
  bgkhebi <= 'Z';
  bgkhebi <= bgkhebi;
  sl <= sl;
end mjesiksggx;



-- Seed after: 18281267877245476987,5375405236294463907
