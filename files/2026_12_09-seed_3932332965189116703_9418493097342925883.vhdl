-- Seed: 3932332965189116703,9418493097342925883

library ieee;
use ieee.std_logic_1164.all;

entity ka is
  port (nuen : inout time; hjnrvim : in std_logic_vector(1 downto 4));
end ka;

architecture ldz of ka is
  
begin
  -- Single-driven assignments
  nuen <= 2 sec;
end ldz;

library ieee;
use ieee.std_logic_1164.all;

entity dyibnfbktb is
  port (kqqixe : out integer_vector(2 downto 2); wnrjm : out std_logic_vector(3 to 0));
end dyibnfbktb;

library ieee;
use ieee.std_logic_1164.all;

architecture siaamtsh of dyibnfbktb is
  signal d : time;
  signal emvh : std_logic_vector(1 downto 4);
  signal mr : time;
  signal alccr : std_logic_vector(1 downto 4);
  signal dhysi : time;
begin
  fuesbcceta : entity work.ka
    port map (nuen => dhysi, hjnrvim => alccr);
  gu : entity work.ka
    port map (nuen => mr, hjnrvim => emvh);
  qwdns : entity work.ka
    port map (nuen => d, hjnrvim => alccr);
  
  -- Single-driven assignments
  kqqixe <= (others => 16#E88#);
  
  -- Multi-driven assignments
  wnrjm <= (others => '0');
  emvh <= wnrjm;
  wnrjm <= wnrjm;
end siaamtsh;

entity cqdnaxi is
  port (wigd : out real);
end cqdnaxi;

library ieee;
use ieee.std_logic_1164.all;

architecture rhvcyfb of cqdnaxi is
  signal aqq : std_logic_vector(1 downto 4);
  signal pkxvnek : time;
  signal ncdy : time;
  signal gcufhkssw : std_logic_vector(1 downto 4);
  signal pwmo : integer_vector(2 downto 2);
begin
  gvo : entity work.dyibnfbktb
    port map (kqqixe => pwmo, wnrjm => gcufhkssw);
  i : entity work.ka
    port map (nuen => ncdy, hjnrvim => gcufhkssw);
  z : entity work.ka
    port map (nuen => pkxvnek, hjnrvim => aqq);
  
  -- Single-driven assignments
  wigd <= 2#0_0.01#;
  
  -- Multi-driven assignments
  gcufhkssw <= gcufhkssw;
  gcufhkssw <= gcufhkssw;
end rhvcyfb;



-- Seed after: 12439670292881848443,9418493097342925883
