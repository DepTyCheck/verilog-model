-- Seed: 9359165875430926081,3863183390627224675

entity hjydiqro is
  port (lvrz : inout boolean; ivqbsp : linkage boolean);
end hjydiqro;

architecture hhuhpts of hjydiqro is
  
begin
  -- Single-driven assignments
  lvrz <= FALSE;
end hhuhpts;

library ieee;
use ieee.std_logic_1164.all;

entity utdiwv is
  port (rvqo : buffer std_logic_vector(3 downto 1); jjg : in time);
end utdiwv;

architecture fctknor of utdiwv is
  signal b : boolean;
  signal hizyu : boolean;
begin
  drtzo : entity work.hjydiqro
    port map (lvrz => hizyu, ivqbsp => b);
  
  -- Multi-driven assignments
  rvqo <= rvqo;
  rvqo <= ('1', 'Z', '0');
  rvqo <= "1X-";
  rvqo <= rvqo;
end fctknor;

library ieee;
use ieee.std_logic_1164.all;

entity ugsbw is
  port (tqrzo : inout bit_vector(2 downto 2); ovrjnokq : in std_logic);
end ugsbw;

library ieee;
use ieee.std_logic_1164.all;

architecture ws of ugsbw is
  signal o : boolean;
  signal wddi : boolean;
  signal y : boolean;
  signal uppzcv : boolean;
  signal vnmtoqven : time;
  signal hhiibg : std_logic_vector(3 downto 1);
begin
  qortoxe : entity work.utdiwv
    port map (rvqo => hhiibg, jjg => vnmtoqven);
  pd : entity work.hjydiqro
    port map (lvrz => uppzcv, ivqbsp => y);
  fjfir : entity work.hjydiqro
    port map (lvrz => wddi, ivqbsp => o);
  
  -- Single-driven assignments
  vnmtoqven <= vnmtoqven;
  tqrzo <= tqrzo;
end ws;



-- Seed after: 12790738590001268527,3863183390627224675
