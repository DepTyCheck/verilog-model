-- Seed: 16073143843543764646,4264563900916752515

library ieee;
use ieee.std_logic_1164.all;

entity eb is
  port (bkkypzssln : inout time; af : in integer; cfnml : inout std_logic_vector(0 to 2); sg : linkage std_logic_vector(4 downto 4));
end eb;

architecture hhdj of eb is
  
begin
  -- Multi-driven assignments
  cfnml <= ('1', 'L', 'X');
  cfnml <= ('H', 'Z', 'W');
  cfnml <= cfnml;
  cfnml <= cfnml;
end hhdj;

library ieee;
use ieee.std_logic_1164.all;

entity qyrnrgwkjr is
  port (mocbv : out std_logic);
end qyrnrgwkjr;

library ieee;
use ieee.std_logic_1164.all;

architecture mjtmix of qyrnrgwkjr is
  signal zksgs : std_logic_vector(4 downto 4);
  signal unfov : std_logic_vector(0 to 2);
  signal dgsdjl : time;
  signal jv : std_logic_vector(4 downto 4);
  signal lnimmkkia : time;
  signal wpileurida : std_logic_vector(4 downto 4);
  signal iqhktzqxjv : std_logic_vector(0 to 2);
  signal oibsc : integer;
  signal vda : time;
begin
  nmehbxtp : entity work.eb
    port map (bkkypzssln => vda, af => oibsc, cfnml => iqhktzqxjv, sg => wpileurida);
  quiynvsij : entity work.eb
    port map (bkkypzssln => lnimmkkia, af => oibsc, cfnml => iqhktzqxjv, sg => jv);
  jlwlydxr : entity work.eb
    port map (bkkypzssln => dgsdjl, af => oibsc, cfnml => unfov, sg => zksgs);
  
  -- Single-driven assignments
  oibsc <= 0_1_0_3_1;
  
  -- Multi-driven assignments
  wpileurida <= (others => 'H');
end mjtmix;



-- Seed after: 17121062480423606439,4264563900916752515
