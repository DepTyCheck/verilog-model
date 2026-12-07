-- Seed: 13410278829073205801,7483803100266808925

library ieee;
use ieee.std_logic_1164.all;

entity pqtozfm is
  port (dqs : out std_logic_vector(0 to 2));
end pqtozfm;

architecture ema of pqtozfm is
  
begin
  
end ema;

library ieee;
use ieee.std_logic_1164.all;

entity zapgkjoc is
  port (sjvdjanqvr : buffer integer; e : inout time; kqnhm : inout std_logic_vector(2 to 0); r : linkage std_logic);
end zapgkjoc;

architecture okvlrw of zapgkjoc is
  
begin
  -- Multi-driven assignments
  kqnhm <= (others => '0');
  kqnhm <= kqnhm;
  kqnhm <= kqnhm;
  kqnhm <= "";
end okvlrw;

library ieee;
use ieee.std_logic_1164.all;

entity dj is
  port (bme : buffer integer; udggfuwnep : out std_logic; gqhxsopsli : in integer);
end dj;

library ieee;
use ieee.std_logic_1164.all;

architecture n of dj is
  signal yewdzp : std_logic_vector(0 to 2);
  signal l : std_logic_vector(0 to 2);
begin
  fapwpi : entity work.pqtozfm
    port map (dqs => l);
  yyuvn : entity work.pqtozfm
    port map (dqs => yewdzp);
  rbhjshj : entity work.pqtozfm
    port map (dqs => l);
  
  -- Single-driven assignments
  bme <= gqhxsopsli;
  
  -- Multi-driven assignments
  l <= l;
end n;



-- Seed after: 14759035118169444102,7483803100266808925
