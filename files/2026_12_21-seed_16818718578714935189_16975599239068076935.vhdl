-- Seed: 16818718578714935189,16975599239068076935

library ieee;
use ieee.std_logic_1164.all;

entity jiw is
  port (mwxxn : buffer std_logic_vector(0 to 2); mskadd : inout std_logic_vector(2 downto 1));
end jiw;

architecture o of jiw is
  
begin
  
end o;

library ieee;
use ieee.std_logic_1164.all;

entity jjxzl is
  port (bbo : in std_logic);
end jjxzl;

library ieee;
use ieee.std_logic_1164.all;

architecture d of jjxzl is
  signal nq : std_logic_vector(2 downto 1);
  signal wymehrcaib : std_logic_vector(0 to 2);
  signal njbudmudou : std_logic_vector(2 downto 1);
  signal djlathlh : std_logic_vector(0 to 2);
begin
  lczvgh : entity work.jiw
    port map (mwxxn => djlathlh, mskadd => njbudmudou);
  sjnhcxrm : entity work.jiw
    port map (mwxxn => wymehrcaib, mskadd => nq);
  
  -- Multi-driven assignments
  djlathlh <= "LWL";
  njbudmudou <= njbudmudou;
  njbudmudou <= ('1', 'L');
end d;

library ieee;
use ieee.std_logic_1164.all;

entity ddlvjgefh is
  port (dldksh : inout bit_vector(0 to 1); tflavdqu : out integer; pcap : in boolean; baaocb : out std_logic);
end ddlvjgefh;

library ieee;
use ieee.std_logic_1164.all;

architecture p of ddlvjgefh is
  signal ajofcp : std_logic_vector(2 downto 1);
  signal zxy : std_logic_vector(0 to 2);
  signal khpsafcc : std_logic_vector(2 downto 1);
  signal pouefiitxw : std_logic_vector(0 to 2);
begin
  wspqep : entity work.jiw
    port map (mwxxn => pouefiitxw, mskadd => khpsafcc);
  oneprwxnp : entity work.jiw
    port map (mwxxn => pouefiitxw, mskadd => khpsafcc);
  wxuscmb : entity work.jiw
    port map (mwxxn => zxy, mskadd => ajofcp);
  afgn : entity work.jiw
    port map (mwxxn => zxy, mskadd => khpsafcc);
  
  -- Single-driven assignments
  dldksh <= ('0', '1');
  tflavdqu <= 0_4_2_4_4;
  
  -- Multi-driven assignments
  pouefiitxw <= "WX-";
end p;



-- Seed after: 18332533477442631424,16975599239068076935
