-- Seed: 7583432644740277027,2091696136730620127

entity vrdmtm is
  port (gdsh : buffer integer; phnmjjgzdn : linkage boolean; wzlzi : in integer_vector(4 downto 3); wagdcl : in integer);
end vrdmtm;

architecture t of vrdmtm is
  
begin
  -- Single-driven assignments
  gdsh <= wagdcl;
end t;

entity qxprrrwu is
  port (gyvkbfi : linkage real; ekrtgruhzt : inout bit);
end qxprrrwu;

architecture nciahynyx of qxprrrwu is
  signal cfcbfze : integer;
  signal yfowswwe : boolean;
  signal iaa : integer_vector(4 downto 3);
  signal abkwop : boolean;
  signal bszjedwyz : integer;
  signal fzxytecyyw : integer;
  signal dxzm : integer_vector(4 downto 3);
  signal q : boolean;
  signal yvd : integer;
  signal est : integer_vector(4 downto 3);
  signal eht : boolean;
  signal funrupn : integer;
begin
  tbzkgh : entity work.vrdmtm
    port map (gdsh => funrupn, phnmjjgzdn => eht, wzlzi => est, wagdcl => yvd);
  ohkcjs : entity work.vrdmtm
    port map (gdsh => yvd, phnmjjgzdn => q, wzlzi => dxzm, wagdcl => fzxytecyyw);
  cn : entity work.vrdmtm
    port map (gdsh => bszjedwyz, phnmjjgzdn => abkwop, wzlzi => iaa, wagdcl => bszjedwyz);
  zfujzssng : entity work.vrdmtm
    port map (gdsh => fzxytecyyw, phnmjjgzdn => yfowswwe, wzlzi => est, wagdcl => cfcbfze);
  
  -- Single-driven assignments
  ekrtgruhzt <= '0';
end nciahynyx;



-- Seed after: 386840354658708089,2091696136730620127
