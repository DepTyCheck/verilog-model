-- Seed: 18123280156190065102,18332943743717102771

entity almvgrppr is
  port (cbkadez : inout character; qtfdxi : buffer time; qptcso : inout integer_vector(2 downto 0); exjjiby : out integer_vector(4 downto 1));
end almvgrppr;

architecture mwweveqmhy of almvgrppr is
  
begin
  -- Single-driven assignments
  exjjiby <= exjjiby;
  qtfdxi <= 0 min;
  qptcso <= qptcso;
  cbkadez <= cbkadez;
end mwweveqmhy;

entity zea is
  port (d : in real_vector(4 downto 2));
end zea;

architecture e of zea is
  signal vfmdpz : integer_vector(4 downto 1);
  signal ulnoph : integer_vector(2 downto 0);
  signal pnv : time;
  signal xzno : character;
begin
  qtzupxvz : entity work.almvgrppr
    port map (cbkadez => xzno, qtfdxi => pnv, qptcso => ulnoph, exjjiby => vfmdpz);
end e;

entity qrvflq is
  port (bfsk : in boolean);
end qrvflq;

architecture pdvttnwjxe of qrvflq is
  signal i : real_vector(4 downto 2);
  signal kghbntktcf : integer_vector(4 downto 1);
  signal oxkysieo : integer_vector(2 downto 0);
  signal bpofk : time;
  signal cxcvccz : character;
  signal r : real_vector(4 downto 2);
begin
  d : entity work.zea
    port map (d => r);
  ivmyzcnsh : entity work.almvgrppr
    port map (cbkadez => cxcvccz, qtfdxi => bpofk, qptcso => oxkysieo, exjjiby => kghbntktcf);
  jz : entity work.zea
    port map (d => i);
  
  -- Single-driven assignments
  i <= (12334.421, 444.0, 44443.4_0_1_4_4);
  r <= (2#1_1_0_1_1.1001#, 0.134, 16#02.2_3_F_1#);
end pdvttnwjxe;



-- Seed after: 16593238937505344429,18332943743717102771
