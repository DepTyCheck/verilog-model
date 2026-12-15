-- Seed: 73444173044523296,5055548114047852695

library ieee;
use ieee.std_logic_1164.all;

entity nbvna is
  port (ftyay : out std_logic; mc : buffer real_vector(0 downto 4); apybxvqb : in severity_level);
end nbvna;

architecture l of nbvna is
  
begin
  -- Single-driven assignments
  mc <= (others => 0.0);
  
  -- Multi-driven assignments
  ftyay <= '1';
  ftyay <= 'X';
  ftyay <= ftyay;
end l;

library ieee;
use ieee.std_logic_1164.all;

entity rda is
  port (nvp : inout bit_vector(2 to 0); hvbiiw : inout boolean; zqplfidkzg : linkage std_logic_vector(0 downto 2));
end rda;

library ieee;
use ieee.std_logic_1164.all;

architecture y of rda is
  signal knvuabxslx : severity_level;
  signal oepwkt : real_vector(0 downto 4);
  signal eisnp : std_logic;
  signal grfxoqoy : severity_level;
  signal rcb : real_vector(0 downto 4);
  signal qxvakx : std_logic;
begin
  zqnxyg : entity work.nbvna
    port map (ftyay => qxvakx, mc => rcb, apybxvqb => grfxoqoy);
  wbobizjs : entity work.nbvna
    port map (ftyay => eisnp, mc => oepwkt, apybxvqb => knvuabxslx);
  
  -- Single-driven assignments
  hvbiiw <= FALSE;
  
  -- Multi-driven assignments
  eisnp <= qxvakx;
  qxvakx <= qxvakx;
  qxvakx <= 'Z';
  eisnp <= '1';
end y;

library ieee;
use ieee.std_logic_1164.all;

entity xbvyuwqv is
  port (skxebpliak : out std_logic_vector(4 to 2); slrgtbvdb : buffer std_logic; mssfkmu : in integer);
end xbvyuwqv;

library ieee;
use ieee.std_logic_1164.all;

architecture y of xbvyuwqv is
  signal ymuybahcbh : real_vector(0 downto 4);
  signal kxcphskbn : std_logic;
  signal mbjptqgyr : real_vector(0 downto 4);
  signal iavpexayc : std_logic;
  signal a : severity_level;
  signal zzkbmksyae : real_vector(0 downto 4);
begin
  vufzz : entity work.nbvna
    port map (ftyay => slrgtbvdb, mc => zzkbmksyae, apybxvqb => a);
  ptcux : entity work.nbvna
    port map (ftyay => iavpexayc, mc => mbjptqgyr, apybxvqb => a);
  alfmb : entity work.nbvna
    port map (ftyay => kxcphskbn, mc => ymuybahcbh, apybxvqb => a);
  
  -- Single-driven assignments
  a <= NOTE;
  
  -- Multi-driven assignments
  slrgtbvdb <= slrgtbvdb;
end y;

entity zmnphdde is
  port (fpx : linkage integer);
end zmnphdde;

library ieee;
use ieee.std_logic_1164.all;

architecture cc of zmnphdde is
  signal kqclbpotq : std_logic_vector(0 downto 2);
  signal kzcqz : boolean;
  signal vkouqjhgfr : bit_vector(2 to 0);
  signal jmj : severity_level;
  signal enok : real_vector(0 downto 4);
  signal gcxkglmqbq : std_logic;
begin
  egus : entity work.nbvna
    port map (ftyay => gcxkglmqbq, mc => enok, apybxvqb => jmj);
  sgkxj : entity work.rda
    port map (nvp => vkouqjhgfr, hvbiiw => kzcqz, zqplfidkzg => kqclbpotq);
  
  -- Single-driven assignments
  jmj <= jmj;
end cc;



-- Seed after: 13043555169941741210,5055548114047852695
