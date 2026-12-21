-- Seed: 1319095088314239590,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity smmj is
  port (ztob : inout std_logic_vector(4 to 3); hjurprpj : linkage real; hz : inout time; af : buffer time);
end smmj;

architecture p of smmj is
  
begin
  -- Single-driven assignments
  hz <= af;
  af <= 0 min;
  
  -- Multi-driven assignments
  ztob <= ztob;
  ztob <= ztob;
  ztob <= "";
end p;

library ieee;
use ieee.std_logic_1164.all;

entity menkq is
  port (jmxb : linkage std_logic; qkkvpiez : inout std_logic_vector(0 to 3));
end menkq;

library ieee;
use ieee.std_logic_1164.all;

architecture jajemv of menkq is
  signal xlcdu : time;
  signal bcyia : time;
  signal hazo : real;
  signal ydgtou : time;
  signal tojoehwlno : time;
  signal b : real;
  signal jvuv : std_logic_vector(4 to 3);
begin
  dn : entity work.smmj
    port map (ztob => jvuv, hjurprpj => b, hz => tojoehwlno, af => ydgtou);
  tmbsqs : entity work.smmj
    port map (ztob => jvuv, hjurprpj => hazo, hz => bcyia, af => xlcdu);
  
  -- Multi-driven assignments
  jvuv <= (others => '0');
  qkkvpiez <= qkkvpiez;
  qkkvpiez <= ('1', 'L', 'Z', '0');
  jvuv <= "";
end jajemv;



-- Seed after: 12457003217646895512,16975599239068076935
