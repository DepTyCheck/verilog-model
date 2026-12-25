-- Seed: 8023771815637718989,15087613411792430773

library ieee;
use ieee.std_logic_1164.all;

entity uqbv is
  port (qyswr : linkage std_logic; ihkknvvk : in std_logic; jppbn : linkage real);
end uqbv;

architecture axjlnwt of uqbv is
  
begin
  
end axjlnwt;

library ieee;
use ieee.std_logic_1164.all;

entity ioqx is
  port (mj : in boolean; xwiyteeqq : out std_logic_vector(3 downto 0); qt : in std_logic_vector(2 downto 4));
end ioqx;

library ieee;
use ieee.std_logic_1164.all;

architecture sfqinkpuq of ioqx is
  signal dqlzs : real;
  signal trgxhtb : std_logic;
begin
  nt : entity work.uqbv
    port map (qyswr => trgxhtb, ihkknvvk => trgxhtb, jppbn => dqlzs);
  
  -- Multi-driven assignments
  trgxhtb <= 'H';
  xwiyteeqq <= ('U', 'L', '1', '1');
end sfqinkpuq;

library ieee;
use ieee.std_logic_1164.all;

entity ylcyrkhskw is
  port (eaez : out boolean; dvymuw : buffer std_logic_vector(3 downto 0));
end ylcyrkhskw;

library ieee;
use ieee.std_logic_1164.all;

architecture gmkzrnhf of ylcyrkhskw is
  signal qyimawrho : real;
  signal npv : std_logic;
  signal orhnaigeap : std_logic;
  signal ieoutzcei : real;
  signal d : std_logic;
  signal ebrxjzi : std_logic_vector(2 downto 4);
  signal hxp : std_logic_vector(3 downto 0);
  signal wln : boolean;
  signal isdybetegd : real;
  signal yh : std_logic;
  signal zfvqcip : std_logic;
begin
  te : entity work.uqbv
    port map (qyswr => zfvqcip, ihkknvvk => yh, jppbn => isdybetegd);
  shsrda : entity work.ioqx
    port map (mj => wln, xwiyteeqq => hxp, qt => ebrxjzi);
  gvgjgiixm : entity work.uqbv
    port map (qyswr => zfvqcip, ihkknvvk => d, jppbn => ieoutzcei);
  gupmougtt : entity work.uqbv
    port map (qyswr => orhnaigeap, ihkknvvk => npv, jppbn => qyimawrho);
  
  -- Single-driven assignments
  eaez <= eaez;
  wln <= TRUE;
  
  -- Multi-driven assignments
  yh <= zfvqcip;
end gmkzrnhf;



-- Seed after: 7274750832265624696,15087613411792430773
