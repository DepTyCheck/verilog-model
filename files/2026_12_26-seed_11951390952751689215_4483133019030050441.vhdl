-- Seed: 11951390952751689215,4483133019030050441

entity wuqxqscuc is
  port (m : linkage time; qxt : in boolean_vector(1 downto 2));
end wuqxqscuc;

architecture l of wuqxqscuc is
  
begin
  
end l;

library ieee;
use ieee.std_logic_1164.all;

entity cxr is
  port (k : inout std_logic);
end cxr;

architecture ogkomnfzw of cxr is
  signal iaibukvgf : boolean_vector(1 downto 2);
  signal frxymfowbx : time;
  signal jpmoeadsfl : boolean_vector(1 downto 2);
  signal b : time;
  signal fsyu : boolean_vector(1 downto 2);
  signal hu : time;
begin
  ux : entity work.wuqxqscuc
    port map (m => hu, qxt => fsyu);
  gkud : entity work.wuqxqscuc
    port map (m => b, qxt => jpmoeadsfl);
  xtllnpzgc : entity work.wuqxqscuc
    port map (m => frxymfowbx, qxt => iaibukvgf);
end ogkomnfzw;

library ieee;
use ieee.std_logic_1164.all;

entity siv is
  port (do : inout real; ph : in integer; eivptqwk : buffer std_logic_vector(0 to 0));
end siv;

architecture ej of siv is
  signal ygga : time;
  signal g : boolean_vector(1 downto 2);
  signal fhbkepviub : time;
begin
  vaybci : entity work.wuqxqscuc
    port map (m => fhbkepviub, qxt => g);
  ims : entity work.wuqxqscuc
    port map (m => ygga, qxt => g);
  
  -- Single-driven assignments
  do <= do;
  g <= (others => TRUE);
  
  -- Multi-driven assignments
  eivptqwk <= "L";
  eivptqwk <= eivptqwk;
end ej;



-- Seed after: 3959096757015290827,4483133019030050441
