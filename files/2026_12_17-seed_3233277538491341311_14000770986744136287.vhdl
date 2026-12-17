-- Seed: 3233277538491341311,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity msrs is
  port (xclf : buffer string(3 to 5); wd : out integer_vector(1 downto 2); pi : buffer std_logic);
end msrs;

architecture gtdffv of msrs is
  
begin
  -- Single-driven assignments
  wd <= (others => 0);
  xclf <= ('o', 'q', 'c');
  
  -- Multi-driven assignments
  pi <= '1';
end gtdffv;

library ieee;
use ieee.std_logic_1164.all;

entity gsh is
  port (kqzoazoxy : buffer integer; xeqdr : linkage std_logic; idjvqeue : linkage bit_vector(3 downto 4));
end gsh;

library ieee;
use ieee.std_logic_1164.all;

architecture adtxoxwr of gsh is
  signal zsfcadqc : std_logic;
  signal cecfwqpzv : integer_vector(1 downto 2);
  signal vxea : string(3 to 5);
begin
  nnasaitcho : entity work.msrs
    port map (xclf => vxea, wd => cecfwqpzv, pi => zsfcadqc);
  
  -- Single-driven assignments
  kqzoazoxy <= 8#01#;
  
  -- Multi-driven assignments
  zsfcadqc <= zsfcadqc;
  zsfcadqc <= zsfcadqc;
  zsfcadqc <= '0';
  zsfcadqc <= '0';
end adtxoxwr;

library ieee;
use ieee.std_logic_1164.all;

entity rmmfi is
  port (d : in real; w : out std_logic; mblyit : buffer std_logic_vector(2 downto 1));
end rmmfi;

library ieee;
use ieee.std_logic_1164.all;

architecture icei of rmmfi is
  signal opvnoljtx : std_logic;
  signal qfdsl : integer_vector(1 downto 2);
  signal zdhntnrnfn : string(3 to 5);
  signal vctmrj : bit_vector(3 downto 4);
  signal dvvornahyr : std_logic;
  signal jr : integer;
  signal wlgghel : std_logic;
  signal mqnw : integer_vector(1 downto 2);
  signal vqdgiqxwtp : string(3 to 5);
  signal oobpghra : integer_vector(1 downto 2);
  signal jxfrmxd : string(3 to 5);
begin
  jfld : entity work.msrs
    port map (xclf => jxfrmxd, wd => oobpghra, pi => w);
  ytjtdqqb : entity work.msrs
    port map (xclf => vqdgiqxwtp, wd => mqnw, pi => wlgghel);
  mwvxhldje : entity work.gsh
    port map (kqzoazoxy => jr, xeqdr => dvvornahyr, idjvqeue => vctmrj);
  nvxulnbok : entity work.msrs
    port map (xclf => zdhntnrnfn, wd => qfdsl, pi => opvnoljtx);
  
  -- Multi-driven assignments
  w <= wlgghel;
  opvnoljtx <= '-';
end icei;



-- Seed after: 15580774353312761116,14000770986744136287
