-- Seed: 16287715278922441549,3863183390627224675

library ieee;
use ieee.std_logic_1164.all;

entity pzjrblvb is
  port (rvyyijxdk : buffer boolean_vector(2 downto 1); yiol : inout std_logic; jqlykq : in time; copgdqoqxt : linkage std_logic_vector(2 to 1));
end pzjrblvb;

architecture yguinb of pzjrblvb is
  
begin
  -- Single-driven assignments
  rvyyijxdk <= (FALSE, FALSE);
  
  -- Multi-driven assignments
  yiol <= 'Z';
  yiol <= 'H';
end yguinb;

entity hmonrfpq is
  port (xfccev : buffer time_vector(1 to 1); q : in string(1 to 2));
end hmonrfpq;

library ieee;
use ieee.std_logic_1164.all;

architecture eygdm of hmonrfpq is
  signal lpuq : std_logic_vector(2 to 1);
  signal dzjf : std_logic;
  signal c : boolean_vector(2 downto 1);
  signal nkikvxfx : boolean_vector(2 downto 1);
  signal hubibcxqdq : std_logic_vector(2 to 1);
  signal zq : time;
  signal uyhfoyf : std_logic;
  signal ygppxaeiju : boolean_vector(2 downto 1);
begin
  wqaj : entity work.pzjrblvb
    port map (rvyyijxdk => ygppxaeiju, yiol => uyhfoyf, jqlykq => zq, copgdqoqxt => hubibcxqdq);
  al : entity work.pzjrblvb
    port map (rvyyijxdk => nkikvxfx, yiol => uyhfoyf, jqlykq => zq, copgdqoqxt => hubibcxqdq);
  cojiwwa : entity work.pzjrblvb
    port map (rvyyijxdk => c, yiol => dzjf, jqlykq => zq, copgdqoqxt => lpuq);
  
  -- Multi-driven assignments
  uyhfoyf <= '-';
  hubibcxqdq <= hubibcxqdq;
  hubibcxqdq <= (others => '0');
  dzjf <= uyhfoyf;
end eygdm;



-- Seed after: 7276928500990255802,3863183390627224675
