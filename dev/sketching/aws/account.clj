(ns sketching.aws.account
  "A synthetic AWS account and its GitHub organization, as the APIs describe them:
  ListRoles, GetAccountAuthorizationDetails, ListInstanceProfiles, DescribeVpcs,
  DescribeSubnets, DescribeRouteTables, DescribeInternetGateways, DescribeNatGateways,
  DescribeAddresses, DescribeSecurityGroups, DescribeInstances, DescribeNetworkInterfaces,
  DescribeLoadBalancers, DescribeTargetGroups, DescribeTargetHealth and GitHub's list of
  organization repositories.

  Resources refer to each other the way the real responses do: by ARN, id and IP address.

  One story runs through the data. The CI runners have public IPs and sit in the security
  group ci-runners, which accepts SSH from anywhere. They deploy the public repository
  deploy-pipeline and run as the role ci-deployer. Its policy deploy-pipeline lets it pass
  the platform roles, shift traffic on the production and staging load balancers, and assume
  the prod-deploy roles, which hold AdministratorAccess.

  `write!` saves the account as resources/aws/account.edn, ready to transact."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [sketching.documents :as documents])
  (:import (java.util Random)))

(set! *warn-on-reflection* true)

(def account "123456789012")
(def partner-account "210987654321")
(def org "acme-corp")

(def default-sizes
  {:vpcs 12 :roles 400 :instances 1500 :security-groups 150 :load-balancers 40})

(def ^:private teams ["payments" "search" "ledger" "identity" "growth" "data" "platform" "mobile" "risk" "notify"])
(def ^:private envs ["prod" "staging" "dev"])

;; ---- randomness
;;
;; One seeded Random makes every value, so the account comes out the same each time.

(defn- below
  "A random integer from 0 up to `n`."
  [^Random rng n]
  (.nextInt rng (int n)))

(defn- hex [^Random rng n]
  (apply str (repeatedly n #(Character/forDigit (.nextInt rng 16) 16))))

(defn- upper-id [^Random rng n]
  (apply str (repeatedly n #(.charAt "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789" (.nextInt rng 36)))))

(defn- pick [^Random rng xs]
  (nth xs (below rng (count xs))))

(defn- picks [^Random rng xs n]
  (vec (distinct (repeatedly n #(pick rng xs)))))

(defn- chance? [^Random rng p]
  (< (.nextDouble rng) p))

(defn- name-tag [value]
  [{"Key" "Name" "Value" value}])

;; ---- IAM

(defn role-arn [acct name]
  (str "arn:aws:iam::" acct ":role/" name))

(defn- aws-policy [name]
  {"PolicyName" name "PolicyArn" (str "arn:aws:iam::aws:policy/" name)})

(defn- account-policy [name]
  {"PolicyName" name "PolicyArn" (str "arn:aws:iam::" account ":policy/" name)})

(def ^:private administrator (aws-policy "AdministratorAccess"))

(def ^:private service-policies
  (mapv aws-policy ["ReadOnlyAccess" "AmazonS3ReadOnlyAccess" "AmazonEC2ReadOnlyAccess"
                    "AmazonSSMManagedInstanceCore" "CloudWatchAgentServerPolicy" "AmazonDynamoDBFullAccess"
                    "AWSLambdaBasicExecutionRole" "AmazonSQSFullAccess" "SecretsManagerReadWrite"]))

(defn- trust-policy [principal]
  {"Version"   "2012-10-17"
   "Statement" [{"Effect"    "Allow"
                 "Principal" principal
                 "Action"    ["sts:AssumeRole"]}]})

(defn- role [rng acct name principal policies]
  {"RoleName"                 name
   "RoleId"                   (str "AROA" (upper-id rng 17))
   "Arn"                      (role-arn acct name)
   "Path"                     "/"
   "MaxSessionDuration"       3600
   "AssumeRolePolicyDocument" (trust-policy principal)
   "AttachedManagedPolicies"  (vec policies)})

(defn- roles
  "ci-deployer, break-glass-admin, a prod-deploy role per team that both may assume, and
  service roles for the rest."
  [rng n]
  (let [ci-deployer (role rng account "ci-deployer"
                          {"AWS" [(role-arn partner-account "github-actions")]}
                          [(account-policy "deploy-pipeline")])
        prod-deploys (for [team teams]
                       (role rng account (str "prod-deploy-" team)
                             {"AWS" [(get ci-deployer "Arn") (role-arn account "break-glass-admin")]}
                             [administrator]))
        break-glass (role rng account "break-glass-admin"
                          {"AWS" [(str "arn:aws:iam::" account ":root")]}
                          [administrator])
        services (for [i (range (- n 12))
                       :let [team (pick rng teams)
                             env (pick rng envs)]]
                   (role rng account (str env "-" team "-" (hex rng 4) "-" i)
                         (if (chance? rng 0.8)
                           {"Service" [(pick rng ["ec2.amazonaws.com" "lambda.amazonaws.com" "ecs-tasks.amazonaws.com"])]}
                           {"AWS" [(role-arn account (str "prod-deploy-" team))]})
                         (cons (account-policy (str team "-app"))
                               (picks rng service-policies (inc (below rng 2))))))]
    (vec (concat [ci-deployer break-glass] prod-deploys services))))

(defn- deploy-pipeline-document
  "What ci-deployer may do: assume the prod-deploy roles, pass the platform roles to the
  instances it launches, and move targets on the production and staging load balancers."
  [roles load-balancers]
  (let [arns (fn [prefix] (vec (for [r roles :when (str/starts-with? (get r "RoleName") prefix)] (get r "Arn"))))
        shifted (remove #(str/includes? (get-in % [:load-balancer "LoadBalancerName"]) "-dev-") load-balancers)]
    {"Version"   "2012-10-17"
     "Statement" [{"Sid"      "AssumeProdDeploy"
                   "Effect"   "Allow"
                   "Action"   ["sts:AssumeRole"]
                   "Resource" (arns "prod-deploy-")}
                  {"Sid"      "PassPlatformRoles"
                   "Effect"   "Allow"
                   "Action"   ["iam:PassRole"]
                   "Resource" (arns "prod-platform-")}
                  {"Sid"      "ShiftTraffic"
                   "Effect"   "Allow"
                   "Action"   ["elasticloadbalancing:RegisterTargets"
                               "elasticloadbalancing:DeregisterTargets"
                               "elasticloadbalancing:ModifyListener"]
                   "Resource" (vec (concat (map #(get-in % [:load-balancer "LoadBalancerArn"]) shifted)
                                           (map #(get-in % [:target-group "TargetGroupArn"]) shifted)))}]}))

(defn- policies
  "Every managed policy the roles attach. deploy-pipeline carries its policy document."
  [rng roles load-balancers]
  (let [attached (frequencies (mapcat #(get % "AttachedManagedPolicies") roles))]
    (vec (for [[{:strs [PolicyName PolicyArn]} n] (sort-by #(get (key %) "PolicyName") attached)]
           (cond-> {"PolicyName"       PolicyName
                    "PolicyId"         (str "ANPA" (upper-id rng 17))
                    "Arn"              PolicyArn
                    "Path"             "/"
                    "DefaultVersionId" "v1"
                    "AttachmentCount"  n
                    "IsAttachable"     true}
             (= "deploy-pipeline" PolicyName)
             (assoc "PolicyVersionList" [{"VersionId"        "v1"
                                          "IsDefaultVersion" true
                                          "Document"         (deploy-pipeline-document roles load-balancers)}]))))))

(defn- instance-profile [rng role]
  (let [name (get role "RoleName")]
    {"InstanceProfileName" name
     "InstanceProfileId"   (str "AIPA" (upper-id rng 17))
     "Arn"                 (str "arn:aws:iam::" account ":instance-profile/" name)
     "Path"                "/"
     "Roles"               [(select-keys role ["RoleName" "RoleId" "Arn" "Path"])]}))

(defn- ec2-role? [role]
  (some #{"ec2.amazonaws.com"} (get-in role ["AssumeRolePolicyDocument" "Statement" 0 "Principal" "Service"])))

;; ---- GitHub

(defn- repo-url [name]
  (str "https://github.com/" org "/" name))

(defn- team-repos [team]
  (for [kind ["api" "worker" "infra"]]
    (str team "-" kind)))

(defn- repos [rng]
  (vec (for [[i name] (map-indexed vector (concat ["deploy-pipeline" "terraform-live" "dotfiles" "handbook"]
                                                    (mapcat team-repos teams)))
             :let [visibility (case name
                                ("deploy-pipeline" "dotfiles") "public"
                                "handbook" "internal"
                                "private")]]
         {"id"             (+ 610000000 (* 7919 i))
          "node_id"        (str "R_kgDO" (upper-id rng 8))
          "name"           name
          "full_name"      (str org "/" name)
          "private"        (not= "public" visibility)
          "visibility"     visibility
          "html_url"       (repo-url name)
          "clone_url"      (str (repo-url name) ".git")
          "ssh_url"        (str "git@github.com:" org "/" name ".git")
          "default_branch" "main"
          "archived"       false
          "fork"           false
          "owner"          {"login" org "type" "Organization"}
          "topics"         (if (= "deploy-pipeline" name) ["ci" "deploy" "aws"] [])})))

;; ---- networks

(defn- private-ip [rng vpc-index]
  (str "10." vpc-index "." (below rng 64) "." (inc (below rng 254))))

(defn- public-ip [rng]
  (str (pick rng [3 18 34 52 54]) "." (below rng 256) "." (below rng 256) "." (inc (below rng 254))))

(defn- vpcs
  "Twelve VPCs named for an environment and a purpose: prod-core, staging-core, dev-core,
  prod-data and so on."
  [rng n]
  (vec (for [i (range n)]
         {"VpcId"     (str "vpc-" (hex rng 17))
          "CidrBlock" (str "10." i ".0.0/16")
          "IsDefault" false
          "OwnerId"   account
          "Tags"      (name-tag (str (nth envs (mod i 3)) "-" (nth ["core" "data" "edge" "tools"] (mod (quot i 3) 4))))})))

(defn- vpc-name [vpc]
  (get-in vpc ["Tags" 0 "Value"]))

(defn- in-vpc [vpc resources]
  (filter #(= (get vpc "VpcId") (get % "VpcId")) resources))

(defn- subnets
  "Four subnets per VPC: public ones in us-east-1a and b, private ones in c and d."
  [rng vpcs]
  (vec (for [[i vpc] (map-indexed vector vpcs)
             [j az] (map-indexed vector ["us-east-1a" "us-east-1b" "us-east-1c" "us-east-1d"])
             :let [public? (< j 2)]]
         {"SubnetId"            (str "subnet-" (hex rng 17))
          "VpcId"               (get vpc "VpcId")
          "AvailabilityZone"    az
          "CidrBlock"           (str "10." i "." (* 16 j) ".0/20")
          "MapPublicIpOnLaunch" public?
          "OwnerId"             account
          "Tags"                (name-tag (str (vpc-name vpc) (if public? "-public-" "-private-") (last az)))})))

(defn- public-subnet? [subnet]
  (get subnet "MapPublicIpOnLaunch"))

(defn- internet-gateways [rng vpcs]
  (vec (for [vpc vpcs]
         {"InternetGatewayId" (str "igw-" (hex rng 17))
          "OwnerId"           account
          "Attachments"       [{"VpcId" (get vpc "VpcId") "State" "available"}]
          "Tags"              (name-tag (str (vpc-name vpc) "-igw"))})))

(defn- nat-gateways
  "A NAT gateway in each VPC's first public subnet, with its Elastic IP and network
  interface."
  [rng vpcs subnets]
  (vec (for [[i vpc] (map-indexed vector vpcs)
             :let [subnet (first (filter public-subnet? (in-vpc vpc subnets)))
                   nat-id (str "nat-" (hex rng 17))
                   eni-id (str "eni-" (hex rng 17))
                   allocation (str "eipalloc-" (hex rng 17))
                   private (str "10." i ".0." (+ 4 (below rng 200)))
                   public (public-ip rng)
                   name (str (vpc-name vpc) "-nat")]]
         {:nat-gateway       {"NatGatewayId"        nat-id
                              "SubnetId"            (get subnet "SubnetId")
                              "VpcId"               (get vpc "VpcId")
                              "State"               "available"
                              "ConnectivityType"    "public"
                              "NatGatewayAddresses" [{"AllocationId"       allocation
                                                      "NetworkInterfaceId" eni-id
                                                      "PrivateIp"          private
                                                      "PublicIp"           public
                                                      "IsPrimary"          true
                                                      "Status"             "succeeded"}]
                              "Tags"                (name-tag name)}
          :address           {"AllocationId"            allocation
                              "PublicIp"                public
                              "Domain"                  "vpc"
                              "AssociationId"           (str "eipassoc-" (hex rng 17))
                              "NetworkInterfaceId"      eni-id
                              "NetworkInterfaceOwnerId" account
                              "PrivateIpAddress"        private
                              "Tags"                    (name-tag (str name "-eip"))}
          :network-interface {"NetworkInterfaceId" eni-id
                              "SubnetId"           (get subnet "SubnetId")
                              "VpcId"              (get vpc "VpcId")
                              "AvailabilityZone"   (get subnet "AvailabilityZone")
                              "Description"        (str "Interface for NAT Gateway " nat-id)
                              "InterfaceType"      "nat_gateway"
                              "OwnerId"            account
                              "PrivateIpAddress"   private
                              "Status"             "in-use"
                              "Association"        {"PublicIp" public "IpOwnerId" account "AllocationId" allocation}}})))

(defn- route-tables
  "Two route tables per VPC. The public one sends 0.0.0.0/0 to the internet gateway for the
  public subnets; the main one sends it to the NAT gateway for the private subnets."
  [rng vpcs subnets internet-gateways nat-gateways]
  (vec (for [[vpc igw nat] (map vector vpcs internet-gateways nat-gateways)
             :let [subnets (in-vpc vpc subnets)]
             [kind target-key target-id main? associated] [["public" "GatewayId" (get igw "InternetGatewayId") false (filter public-subnet? subnets)]
                                                           ["private" "NatGatewayId" (get nat "NatGatewayId") true (remove public-subnet? subnets)]]
             :let [table-id (str "rtb-" (hex rng 17))
                   association (fn [subnet]
                                 (cond-> {"RouteTableAssociationId" (str "rtbassoc-" (hex rng 17))
                                          "RouteTableId"            table-id
                                          "Main"                    (nil? subnet)
                                          "AssociationState"        {"State" "associated"}}
                                   subnet (assoc "SubnetId" (get subnet "SubnetId"))))]]
         {"RouteTableId" table-id
          "VpcId"        (get vpc "VpcId")
          "OwnerId"      account
          "Routes"       [{"DestinationCidrBlock" (get vpc "CidrBlock") "GatewayId" "local" "Origin" "CreateRouteTable" "State" "active"}
                          {"DestinationCidrBlock" "0.0.0.0/0" target-key target-id "Origin" "CreateRoute" "State" "active"}]
          "Associations" (vec (concat (when main? [(association nil)])
                                      (map association associated)))
          "Tags"         (name-tag (str (vpc-name vpc) "-" kind))})))

(defn- ip-permission [from to cidrs group-pairs]
  (cond-> {"IpProtocol" "tcp" "FromPort" from "ToPort" to}
    (seq cidrs)       (assoc "IpRanges" (vec (for [c cidrs] {"CidrIp" c})))
    (seq group-pairs) (assoc "UserIdGroupPairs" (vec group-pairs))))

(defn- security-groups
  "ci-runners, open to SSH from anywhere, and `n` more. Most accept 8080 from a few other
  groups; a few accept Postgres from a group in the partner account."
  [rng n vpcs]
  (let [others (vec (for [i (range n)
                          :let [vpc (pick rng vpcs)]]
                      {"GroupId"     (str "sg-" (hex rng 17))
                       "GroupName"   (str (pick rng envs) "-" (pick rng teams) "-" i)
                       "Description" "managed by terraform"
                       "VpcId"       (get vpc "VpcId")
                       "OwnerId"     account}))
        ci-runners {"GroupId"     (str "sg-" (hex rng 17))
                    "GroupName"   "ci-runners"
                    "Description" "CI runners"
                    "VpcId"       (get (first vpcs) "VpcId")
                    "OwnerId"     account}
        groups (conj others ci-runners)
        ids (mapv #(get % "GroupId") groups)]
    (vec (for [group groups]
           (assoc group "IpPermissions"
                  (if (= ci-runners group)
                    [(ip-permission 22 22 ["0.0.0.0/0"] nil)
                     (ip-permission 443 443 ["10.0.0.0/8"] nil)]
                    (vec (concat
                           [(ip-permission 443 443 [(pick rng ["10.0.0.0/8" "10.1.0.0/16" "0.0.0.0/0"])] nil)]
                           (when (chance? rng 0.7)
                             [(ip-permission 8080 8080 nil
                                             (for [peer (picks rng ids (inc (below rng 3)))]
                                               {"GroupId" peer "UserId" account}))])
                           (when (chance? rng 0.05)
                             [(ip-permission 5432 5432 nil
                                             [{"GroupId" (str "sg-" (hex rng 17)) "UserId" partner-account}])])))))))))

;; ---- EC2

(defn- network-interface [rng subnet vpc-index groups description attachment]
  (let [private (private-ip rng vpc-index)]
    (cond-> {"NetworkInterfaceId" (str "eni-" (hex rng 17))
             "SubnetId"           (get subnet "SubnetId")
             "VpcId"              (get subnet "VpcId")
             "AvailabilityZone"   (get subnet "AvailabilityZone")
             "Description"        description
             "InterfaceType"      "interface"
             "OwnerId"            account
             "PrivateIpAddress"   private
             "Groups"             (vec (for [g groups] (select-keys g ["GroupId" "GroupName"])))
             "Status"             "in-use"}
      attachment (assoc "Attachment" attachment))))

(defn- instances
  "`n` instances, each with its primary network interface. The first twelve are the CI
  runners: ci-runners, ci-deployer, deploy-pipeline and a public IP each."
  [rng n subnets vpcs groups profiles]
  (let [vpc-index (into {} (map-indexed (fn [i vpc] [(get vpc "VpcId") i]) vpcs))
        ci-group (first (filter #(= "ci-runners" (get % "GroupName")) groups))
        ci-profile (first (filter #(= "ci-deployer" (get % "InstanceProfileName")) profiles))
        other-groups (remove #{ci-group} groups)]
    (vec (for [i (range n)
               :let [ci? (< i 12)
                     subnet (if ci? (first subnets) (pick rng subnets))
                     same-vpc (filter #(= (get subnet "VpcId") (get % "VpcId")) other-groups)
                     groups (if ci?
                              [ci-group]
                              (picks rng (vec (if (seq same-vpc) same-vpc other-groups)) (inc (below rng 2))))
                     profile (if ci?
                               ci-profile
                               (when (chance? rng 0.7) (pick rng (remove #{ci-profile} profiles))))
                     instance-id (str "i-" (hex rng 17))
                     attachment {"AttachmentId"    (str "eni-attach-" (hex rng 17))
                                 "DeviceIndex"     0
                                 "Status"          "attached"
                                 "InstanceId"      instance-id
                                 "InstanceOwnerId" account}
                     nic (network-interface rng subnet (vpc-index (get subnet "VpcId")) groups "Primary network interface" attachment)
                     public (when (or ci? (and (public-subnet? subnet) (chance? rng 0.3)))
                              (public-ip rng))
                     team (if ci? "platform" (pick rng teams))
                     repo (if ci? "deploy-pipeline" (pick rng (vec (team-repos team))))]]
           {:instance
            (cond-> {"InstanceId"        instance-id
                     "ImageId"           (str "ami-" (hex rng 17))
                     "InstanceType"      (pick rng ["t3.micro" "t3.large" "m6i.xlarge" "c6i.2xlarge" "r6i.large"])
                     "State"             {"Code" 16 "Name" "running"}
                     "SubnetId"          (get subnet "SubnetId")
                     "VpcId"             (get subnet "VpcId")
                     "PrivateIpAddress"  (get nic "PrivateIpAddress")
                     "SecurityGroups"    (vec (for [g groups] (select-keys g ["GroupId" "GroupName"])))
                     "NetworkInterfaces" [(-> nic
                                              (select-keys ["NetworkInterfaceId" "SubnetId" "VpcId" "PrivateIpAddress" "Groups" "Status"])
                                              (assoc "Attachment" (dissoc attachment "InstanceId" "InstanceOwnerId")))]
                     "Tags"              [{"Key" "Name" "Value" (if ci? (str "ci-runner-" i) (str team "-" i))}
                                          {"Key" "team" "Value" team}
                                          {"Key" "repository" "Value" (repo-url repo)}]}
              profile (assoc "IamInstanceProfile" {"Arn" (get profile "Arn") "Id" (get profile "InstanceProfileId")})
              public  (assoc "PublicIpAddress" public))

            :network-interface
            (cond-> nic
              public (assoc "Association" {"PublicIp" public "IpOwnerId" "amazon"}))}))))

;; ---- load balancers

(defn- load-balancers
  "`n` application load balancers in two subnets each, with a target group of a few
  instances in the same VPC."
  [rng n subnets vpcs groups instances]
  (vec (for [i (range n)
             :let [vpc (pick rng vpcs)
                   lb-subnets (picks rng (vec (in-vpc vpc subnets)) 2)
                   name (str (pick rng teams) "-" (pick rng envs) "-" i)
                   arn (str "arn:aws:elasticloadbalancing:us-east-1:" account ":loadbalancer/app/" name "/" (hex rng 16))
                   target-group-arn (str "arn:aws:elasticloadbalancing:us-east-1:" account ":targetgroup/" name "/" (hex rng 16))
                   same-vpc (filterv #(= (get vpc "VpcId") (get-in % [:instance "VpcId"])) instances)
                   targets (picks rng (if (seq same-vpc) same-vpc instances) (+ 2 (below rng 8)))
                   lb-groups (picks rng (vec (in-vpc vpc groups)) 1)
                   vpc-index (.indexOf ^java.util.List (mapv #(get % "VpcId") vpcs) (get vpc "VpcId"))]]
         {:load-balancer      {"LoadBalancerArn"   arn
                               "LoadBalancerName"  name
                               "DNSName"           (str name "-" (hex rng 8) ".us-east-1.elb.amazonaws.com")
                               "Scheme"            (pick rng ["internet-facing" "internal"])
                               "Type"              "application"
                               "VpcId"             (get vpc "VpcId")
                               "SecurityGroups"    (mapv #(get % "GroupId") lb-groups)
                               "AvailabilityZones" (vec (for [s lb-subnets]
                                                          {"ZoneName" (get s "AvailabilityZone") "SubnetId" (get s "SubnetId")}))}
          :target-group       {"TargetGroupArn"   target-group-arn
                               "TargetGroupName"  name
                               "Protocol"         "HTTP"
                               "Port"             8080
                               "VpcId"            (get vpc "VpcId")
                               "LoadBalancerArns" [arn]}
          :target-health      {"TargetGroupArn"           target-group-arn
                               "TargetHealthDescriptions" (vec (for [t targets]
                                                                 {"Target"       {"Id" (get-in t [:instance "InstanceId"]) "Port" 8080}
                                                                  "TargetHealth" {"State" "healthy"}}))}
          :network-interfaces (vec (for [s lb-subnets]
                                     (network-interface rng s vpc-index lb-groups (str "ELB app/" name "/" (hex rng 16)) nil)))})))

;; ---- the account

(defn generate
  "Every resource of the account, by the namespace it loads under."
  ([] (generate {}))
  ([{:keys [seed] :or {seed 42} :as opts}]
   (let [sizes (merge default-sizes opts)
         rng (Random. seed)
         roles (roles rng (:roles sizes))
         profiles (mapv #(instance-profile rng %) (filter ec2-role? roles))
         profiles (into [(instance-profile rng (first roles))] profiles)
         vpcs (vpcs rng (:vpcs sizes))
         subnets (subnets rng vpcs)
         internet-gateways (internet-gateways rng vpcs)
         nats (nat-gateways rng vpcs subnets)
         route-tables (route-tables rng vpcs subnets internet-gateways (map :nat-gateway nats))
         groups (security-groups rng (:security-groups sizes) vpcs)
         instances (instances rng (:instances sizes) subnets vpcs groups profiles)
         load-balancers (load-balancers rng (:load-balancers sizes) subnets vpcs groups instances)]
     {"aws.iam.role"              roles
      "aws.iam.policy"            (policies rng roles load-balancers)
      "aws.iam.instance-profile"  profiles
      "aws.ec2.vpc"               vpcs
      "aws.ec2.subnet"            subnets
      "aws.ec2.route-table"       route-tables
      "aws.ec2.internet-gateway"  internet-gateways
      "aws.ec2.nat-gateway"       (mapv :nat-gateway nats)
      "aws.ec2.address"           (mapv :address nats)
      "aws.ec2.security-group"    groups
      "aws.ec2.instance"          (mapv :instance instances)
      "aws.ec2.network-interface" (vec (concat (map :network-interface instances)
                                               (mapcat :network-interfaces load-balancers)
                                               (map :network-interface nats)))
      "aws.elbv2.load-balancer"   (mapv :load-balancer load-balancers)
      "aws.elbv2.target-group"    (mapv :target-group load-balancers)
      "aws.elbv2.target-health"   (mapv :target-health load-balancers)
      "github.repo"               (repos rng)})))

(def edn-path "resources/aws/account.edn")

(defn write!
  "Writes the account's schema and transaction data to resources/aws/account.edn, one
  attribute or entity per line. `opts` sizes the account; see `default-sizes`."
  [opts]
  (let [documents (generate opts)
        tx-data (for [[ns docs] documents doc docs]
                  (documents/entity ns doc))]
    (io/make-parents edn-path)
    (with-open [w (io/writer edn-path)]
      (binding [*out* w
                *print-namespace-maps* false]
        (println "{:schema")
        (println " [")
        (run! prn (documents/schema documents))
        (println " ]")
        (println " :tx-data")
        (println " [")
        (run! prn tx-data)
        (println " ]}")))
    (println "Wrote" (count tx-data) "entities to" edn-path)))
