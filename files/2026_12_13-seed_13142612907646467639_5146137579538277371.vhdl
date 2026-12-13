-- Seed: 13142612907646467639,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity nahq is
  port (weffzhebtm : buffer std_logic_vector(3 downto 2));
end nahq;

architecture v of nahq is
  
begin
  
end v;

library ieee;
use ieee.std_logic_1164.all;

entity aquuisumc is
  port (jv : inout std_logic_vector(1 downto 3));
end aquuisumc;

library ieee;
use ieee.std_logic_1164.all;

architecture nzjo of aquuisumc is
  signal wjhysv : std_logic_vector(3 downto 2);
  signal gvsbww : std_logic_vector(3 downto 2);
  signal weadddi : std_logic_vector(3 downto 2);
begin
  gufbia : entity work.nahq
    port map (weffzhebtm => weadddi);
  bdqo : entity work.nahq
    port map (weffzhebtm => weadddi);
  q : entity work.nahq
    port map (weffzhebtm => gvsbww);
  qxl : entity work.nahq
    port map (weffzhebtm => wjhysv);
  
  -- Multi-driven assignments
  weadddi <= ('1', '-');
  gvsbww <= "UX";
  weadddi <= weadddi;
end nzjo;



-- Seed after: 11376140451882255924,5146137579538277371
