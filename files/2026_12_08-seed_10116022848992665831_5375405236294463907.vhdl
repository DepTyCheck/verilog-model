-- Seed: 10116022848992665831,5375405236294463907

entity whkk is
  port (tcbd : linkage time);
end whkk;

architecture ckrvt of whkk is
  
begin
  
end ckrvt;

library ieee;
use ieee.std_logic_1164.all;

entity ejnhwltr is
  port (wuuqtksm : in std_logic_vector(3 downto 4));
end ejnhwltr;

architecture rotskunbh of ejnhwltr is
  signal bcslykkczb : time;
  signal eudtogc : time;
begin
  oc : entity work.whkk
    port map (tcbd => eudtogc);
  oe : entity work.whkk
    port map (tcbd => bcslykkczb);
end rotskunbh;

library ieee;
use ieee.std_logic_1164.all;

entity e is
  port (coyanh : out bit; g : in std_logic_vector(0 to 4));
end e;

library ieee;
use ieee.std_logic_1164.all;

architecture rydowpl of e is
  signal ozwepaf : std_logic_vector(3 downto 4);
  signal vgnqzkol : std_logic_vector(3 downto 4);
  signal rkazq : time;
  signal jkqtl : std_logic_vector(3 downto 4);
begin
  xfgzm : entity work.ejnhwltr
    port map (wuuqtksm => jkqtl);
  sqtdkfmlvu : entity work.whkk
    port map (tcbd => rkazq);
  tfeywowe : entity work.ejnhwltr
    port map (wuuqtksm => vgnqzkol);
  ainiksws : entity work.ejnhwltr
    port map (wuuqtksm => ozwepaf);
  
  -- Single-driven assignments
  coyanh <= coyanh;
  
  -- Multi-driven assignments
  ozwepaf <= jkqtl;
  ozwepaf <= jkqtl;
end rydowpl;



-- Seed after: 8796520446379599070,5375405236294463907
