-- Seed: 15211016821514987209,14000770986744136287

entity pylffa is
  port (ko : buffer boolean_vector(3 to 4));
end pylffa;

architecture ynrjjyi of pylffa is
  
begin
  
end ynrjjyi;

library ieee;
use ieee.std_logic_1164.all;

entity tx is
  port (gjaefafrd : inout time; mfubtnemju : in std_logic; diklau : buffer time);
end tx;

architecture paeyhgb of tx is
  signal accpyhamll : boolean_vector(3 to 4);
  signal vwz : boolean_vector(3 to 4);
  signal cd : boolean_vector(3 to 4);
begin
  uxdgb : entity work.pylffa
    port map (ko => cd);
  i : entity work.pylffa
    port map (ko => vwz);
  ozfso : entity work.pylffa
    port map (ko => accpyhamll);
end paeyhgb;

library ieee;
use ieee.std_logic_1164.all;

entity qteodgbnus is
  port (nyw : inout std_logic; cxhf : in integer_vector(0 downto 4); nujltems : out time; mvaplfm : linkage time);
end qteodgbnus;

architecture ynuzuljsu of qteodgbnus is
  signal cwjxgyued : boolean_vector(3 to 4);
  signal yt : time;
begin
  bbkqbjgt : entity work.tx
    port map (gjaefafrd => yt, mfubtnemju => nyw, diklau => nujltems);
  tjlwbjsdgj : entity work.pylffa
    port map (ko => cwjxgyued);
  
  -- Multi-driven assignments
  nyw <= nyw;
  nyw <= 'L';
  nyw <= '1';
  nyw <= 'U';
end ynuzuljsu;



-- Seed after: 15332503314352578518,14000770986744136287
