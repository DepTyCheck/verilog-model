-- Seed: 8229223995086359736,13336116871805595947

library ieee;
use ieee.std_logic_1164.all;

entity abdzlspe is
  port (kieplroxg : in time; pbwmxxetbp : out std_logic; tw : buffer std_logic_vector(4 to 3));
end abdzlspe;

architecture jy of abdzlspe is
  
begin
  
end jy;

entity kgnel is
  port (ergvezht : buffer severity_level; nxqfqngnl : linkage bit);
end kgnel;

architecture znrodii of kgnel is
  
begin
  -- Single-driven assignments
  ergvezht <= WARNING;
end znrodii;

library ieee;
use ieee.std_logic_1164.all;

entity jabgjmng is
  port (tckye : in boolean_vector(1 to 3); eioglssl : buffer std_logic_vector(3 to 2); uztft : inout std_logic);
end jabgjmng;

library ieee;
use ieee.std_logic_1164.all;

architecture jeaogwc of jabgjmng is
  signal xdvkzed : std_logic_vector(4 to 3);
  signal cfaiz : std_logic_vector(4 to 3);
  signal imregxly : std_logic;
  signal mzk : std_logic;
  signal apgonlhjnb : time;
begin
  fqn : entity work.abdzlspe
    port map (kieplroxg => apgonlhjnb, pbwmxxetbp => mzk, tw => eioglssl);
  gp : entity work.abdzlspe
    port map (kieplroxg => apgonlhjnb, pbwmxxetbp => imregxly, tw => cfaiz);
  omdnizhb : entity work.abdzlspe
    port map (kieplroxg => apgonlhjnb, pbwmxxetbp => mzk, tw => xdvkzed);
  
  -- Single-driven assignments
  apgonlhjnb <= apgonlhjnb;
  
  -- Multi-driven assignments
  uztft <= 'H';
end jeaogwc;

entity hgydaw is
  port (zbpnt : in real; wynw : linkage bit);
end hgydaw;

library ieee;
use ieee.std_logic_1164.all;

architecture ftxgvzhy of hgydaw is
  signal uataingvsq : boolean_vector(1 to 3);
  signal tag : std_logic_vector(3 to 2);
  signal eulxof : std_logic;
  signal sjerelfebe : std_logic_vector(4 to 3);
  signal ejoufx : std_logic;
  signal qptwp : time;
begin
  iljkyx : entity work.abdzlspe
    port map (kieplroxg => qptwp, pbwmxxetbp => ejoufx, tw => sjerelfebe);
  ofkxomh : entity work.abdzlspe
    port map (kieplroxg => qptwp, pbwmxxetbp => eulxof, tw => tag);
  s : entity work.abdzlspe
    port map (kieplroxg => qptwp, pbwmxxetbp => ejoufx, tw => sjerelfebe);
  bsgabmuuu : entity work.jabgjmng
    port map (tckye => uataingvsq, eioglssl => tag, uztft => eulxof);
  
  -- Single-driven assignments
  qptwp <= 2#0.10100# ns;
  uataingvsq <= uataingvsq;
  
  -- Multi-driven assignments
  ejoufx <= ejoufx;
  tag <= "";
  sjerelfebe <= (others => '0');
  eulxof <= 'W';
end ftxgvzhy;



-- Seed after: 13748981913089493869,13336116871805595947
