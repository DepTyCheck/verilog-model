-- Seed: 2955268842971291504,7238686350823622105

library ieee;
use ieee.std_logic_1164.all;

entity yn is
  port (adv : buffer std_logic);
end yn;

architecture ov of yn is
  
begin
  -- Multi-driven assignments
  adv <= 'H';
  adv <= 'Z';
end ov;

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (xyex : buffer real; tujeok : out std_logic_vector(4 to 0));
end e;

library ieee;
use ieee.std_logic_1164.all;

architecture dnavq of e is
  signal gmm : std_logic;
begin
  gnxiyz : entity work.yn
    port map (adv => gmm);
  
  -- Single-driven assignments
  xyex <= 0213.1_2_3;
  
  -- Multi-driven assignments
  tujeok <= "";
  tujeok <= (others => '0');
end dnavq;

entity xqk is
  port (unytz : inout bit_vector(0 to 3); gksvewmtg : in integer_vector(0 to 2); mtlcnu : in real);
end xqk;

library ieee;
use ieee.std_logic_1164.all;

architecture kyrrve of xqk is
  signal mabbgutocn : std_logic;
begin
  afbf : entity work.yn
    port map (adv => mabbgutocn);
  
  -- Single-driven assignments
  unytz <= unytz;
  
  -- Multi-driven assignments
  mabbgutocn <= mabbgutocn;
  mabbgutocn <= mabbgutocn;
end kyrrve;



-- Seed after: 6286989466860851526,7238686350823622105
