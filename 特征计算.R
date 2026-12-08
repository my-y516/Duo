
features = function(data.training){
 
  ##Specific heat capacity比热容
  data.training$shc = (524*data.training$Ti + 444*data.training$Ni + 144*data.training$Hf)
  ##Valence electron concentration(VEC)价电子浓度
  data.training$VEC = (4*data.training$Ti + 10*data.training$Ni +4*data.training$Hf)
  ##Density 密度
  data.training$D = (4.5*data.training$Ti + 8.91*data.training$Ni + 13.28*data.training$Hf)
  ##Radius半径
  data.training$r = (1.462*data.training$Ti + 1.246*data.training$Ni + 1.578*data.training$Hf)
  ##Pauling electronegativity 电负性
  data.training$pe = (1.54*data.training$Ti + 1.91*data.training$Ni +1.3*data.training$Hf)
  ##metling point熔点
  data.training$mp = (1941*data.training$Ti + 1728*data.training$Ni +2506*data.training$Hf)
  ##Energy of first ionisation第一电离能
  data.training$ei = (658.813*data.training$Ti + 737.129*data.training$Ni + 658.519*data.training$Hf)
  ##Relative atomic mas相对原子质量
  data.training$ram = (47.867*data.training$Ti + 58.693*data.training$Ni + 178.486*data.training$Hf)
  ##Enthalpy of fusion熔化焓
  data.training$ef = (18.7*data.training$Ti + 17.2*data.training$Ni+25.5*data.training$Hf)
  ##Resistivity
  data.training$re = (400*data.training$Ti + 70*data.training$Ni + 300*data.training$Hf)
  ##Electron Affinity
  data.training$af = (7.6*data.training$Ti + 112*data.training$Ni + 0*data.training$Hf)
  ##van der Waals radius
  data.training$vdwr = (2.46*data.training$Ti + 2.4*data.training$Ni + 2.53*data.training$Hf)
  ##Neutron Mass Absorptio
  data.training$nma = (0.0044*data.training$Ti + 0.0026*data.training$Ni + +0.02*data.training$Hf)
  ##Valence Electron Potential
  data.training$vep = (95.2*data.training$Ti + 42*data.training$Ni + 81*data.training$Hf)
  ##Electrochemical Equivalent
  data.training$ee = (0.4468*data.training$Ti + 1.095*data.training$Ni + 1.6649*data.training$Hf)
  ##Young's modulus
  data.training$ym = (116*data.training$Ti + 200*data.training$Ni + 78*data.training$Hf)
  ##Shear(Rigidity) modulus
  data.training$sm = (44*data.training$Ti + 76*data.training$Ni + 30*data.training$Hf)
  ##Poisson's ratio
  data.training$pr = (0.32*data.training$Ti + 0.31*data.training$Ni + 0.37*data.training$Hf)
  ##Electron Work Function 电子功函数
  data.training$ewf = (4.33*data.training$Ti + 5015*data.training$Ni + 3.9*data.training$Hf)
  ##Coefficient of lineal thermal expansion/K-1 热扩散系数
  data.training$clte = (8.35*data.training$Ti + 13.3*data.training$Ni + 5.9*data.training$Hf)
  
  
  return(data.training)
}
